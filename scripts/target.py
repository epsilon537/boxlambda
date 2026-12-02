#!/usr/bin/env python3

# BoxLambda target interaction script.
# This script is a wrapper around openocd, openFPGAloader and mcopy.
# It allows the user to:
# - reset the target
# - flash or load a bitstream, bootloader, and/or application image.
# - upload or download a directory as RAM disk image.
# - attach a debugger.
# - forward Linux keyboard input to the BoxLambda USB-HID peripheral.

import argparse
import socket
import subprocess
import selectors
import sys
import time
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent
OPENOCD_CFG = f"{SCRIPT_DIR}/openocd.cfg"

# USB-HID register offsets.
REG_STATUS = 0x08
REG_KEY_MODS = 0x0C
REG_KEYS = 0x10
REG_MOUSE = 0x14

DEFAULT_USB_HID_BASE = 0x10000040
DEFAULT_USB_HID_MOUSE_BASE = 0x10000080
OPENOCD_TCL_PORT = 6666

try:
    from evdev import InputDevice, ecodes, list_devices
except ImportError:
    InputDevice = None
    ecodes = None


def linux_key_to_hid():
    """Build Linux evdev KEY_* -> USB HID keyboard usage mapping."""
    pairs = {}

    def add(name, usage):
        code = getattr(ecodes, "KEY_" + name, None)
        if code is not None:
            pairs[code] = usage

    # A-Z: HID usages 0x04..0x1d.
    for i, letter in enumerate("ABCDEFGHIJKLMNOPQRSTUVWXYZ"):
        add(letter, 0x04 + i)

    # 1..9, 0: HID usages 0x1e..0x27.
    for i, digit in enumerate("123456789"):
        add(digit, 0x1E + i)
    add("0", 0x27)

    fixed = {
        "ENTER": 0x28,
        "ESC": 0x29,
        "BACKSPACE": 0x2A,
        "TAB": 0x2B,
        "SPACE": 0x2C,
        "MINUS": 0x2D,
        "EQUAL": 0x2E,
        "LEFTBRACE": 0x2F,
        "RIGHTBRACE": 0x30,
        "BACKSLASH": 0x31,
        "102ND": 0x32,
        "SEMICOLON": 0x33,
        "APOSTROPHE": 0x34,
        "GRAVE": 0x35,
        "COMMA": 0x36,
        "DOT": 0x37,
        "SLASH": 0x38,
        "CAPSLOCK": 0x39,
        "F1": 0x3A,
        "F2": 0x3B,
        "F3": 0x3C,
        "F4": 0x3D,
        "F5": 0x3E,
        "F6": 0x3F,
        "F7": 0x40,
        "F8": 0x41,
        "F9": 0x42,
        "F10": 0x43,
        "F11": 0x44,
        "F12": 0x45,
        "PRINT": 0x46,
        "SCROLLLOCK": 0x47,
        "PAUSE": 0x48,
        "INSERT": 0x49,
        "HOME": 0x4A,
        "PAGEUP": 0x4B,
        "DELETE": 0x4C,
        "END": 0x4D,
        "PAGEDOWN": 0x4E,
        "RIGHT": 0x4F,
        "LEFT": 0x50,
        "DOWN": 0x51,
        "UP": 0x52,
        "NUMLOCK": 0x53,
        "KPSLASH": 0x54,
        "KPASTERISK": 0x55,
        "KPMINUS": 0x56,
        "KPPLUS": 0x57,
        "KPENTER": 0x58,
        "KP1": 0x59,
        "KP2": 0x5A,
        "KP3": 0x5B,
        "KP4": 0x5C,
        "KP5": 0x5D,
        "KP6": 0x5E,
        "KP7": 0x5F,
        "KP8": 0x60,
        "KP9": 0x61,
        "KP0": 0x62,
        "KPDOT": 0x63,
        "COMPOSE": 0x65,
        "POWER": 0x66,
        "KPEQUAL": 0x67,
        "F13": 0x68,
        "F14": 0x69,
        "F15": 0x6A,
        "F16": 0x6B,
        "F17": 0x6C,
        "F18": 0x6D,
        "F19": 0x6E,
        "F20": 0x6F,
        "F21": 0x70,
        "F22": 0x71,
        "F23": 0x72,
        "F24": 0x73,
        "HELP": 0x75,
        "MENU": 0x76,
        "UNDO": 0x7A,
        "CUT": 0x7B,
        "COPY": 0x7C,
        "PASTE": 0x7D,
        "FIND": 0x7E,
        "MUTE": 0x7F,
        "VOLUMEUP": 0x80,
        "VOLUMEDOWN": 0x81,
    }

    for name, usage in fixed.items():
        add(name, usage)

    return pairs


class OpenOCDTcl:
    """Minimal client for OpenOCD's Tcl RPC port."""

    def __init__(self, host="127.0.0.1", port=OPENOCD_TCL_PORT):
        self.sock = socket.create_connection((host, port), timeout=5.0)
        self.sock.settimeout(5.0)

    def command(self, command):
        self.sock.sendall(command.encode("ascii") + b"\x1a")
        response = bytearray()

        while True:
            chunk = self.sock.recv(4096)
            if not chunk:
                raise ConnectionError("OpenOCD closed the Tcl connection")

            marker = chunk.find(b"\x1a")
            if marker >= 0:
                response.extend(chunk[:marker])
                return response.decode("utf-8", errors="replace").strip()

            response.extend(chunk)

    def close(self):
        self.sock.close()


class KeyboardInjector:
    def __init__(self, ocd, base, verbose=False):
        self.ocd = ocd
        self.base = base
        self.verbose = verbose
        self.pressed = set()
        self.modifiers = 0

        self.key_to_hid = linux_key_to_hid()

        self.modifier_usages = {
            ecodes.KEY_LEFTCTRL: 1 << 0,
            ecodes.KEY_LEFTSHIFT: 1 << 1,
            ecodes.KEY_LEFTALT: 1 << 2,
            ecodes.KEY_LEFTMETA: 1 << 3,
            ecodes.KEY_RIGHTCTRL: 1 << 4,
            ecodes.KEY_RIGHTSHIFT: 1 << 5,
            ecodes.KEY_RIGHTALT: 1 << 6,
            ecodes.KEY_RIGHTMETA: 1 << 7,
        }

        # Initialize the USB-HID keyboard registers.
        self.ocd.command(f"mww 0x{base + REG_STATUS:08x} 0x9")

    def send_report(self):
        # The hardware register has four 8-bit key slots.
        usages = sorted(self.key_to_hid[key] for key in self.pressed if key in self.key_to_hid)

        if len(usages) > 4:
            # HID ErrorRollOver usage in every available key slot.
            usages = [0x01] * 4
        else:
            usages += [0] * (4 - len(usages))

        keys_word = sum(usage << (8 * i) for i, usage in enumerate(usages))

        # Keep these ordered: writing KEYS triggers the USB report IRQ.
        self.ocd.command(
            f"mww 0x{self.base + REG_KEY_MODS:08x} "
            f"0x{self.modifiers:02x}; "
            f"mww 0x{self.base + REG_KEYS:08x} "
            f"0x{keys_word:08x}"
        )

        if self.verbose:
            print(f"mods=0x{self.modifiers:02x} keys={usages} (KEYS=0x{keys_word:08x})")

    def handle_key(self, code, value):
        # evdev values: 0=release, 1=press, 2=autorepeat.
        if value == 2:
            return

        if code in self.modifier_usages:
            bit = self.modifier_usages[code]
            if value == 1:
                self.modifiers |= bit
            else:
                self.modifiers &= ~bit

        elif code in self.key_to_hid:
            if value == 1:
                self.pressed.add(code)
            else:
                self.pressed.discard(code)

        else:
            return

        self.send_report()

    def release_all(self):
        self.pressed.clear()
        self.modifiers = 0
        self.send_report()


class MouseInjector:
    """Forward Linux relative mouse motion and buttons to a USB-HID device."""

    def __init__(self, ocd, base, verbose=False):
        self.ocd = ocd
        self.base = base
        self.verbose = verbose
        self.dx = 0
        self.dy = 0
        self.buttons = 0

        # USB-HID mouse reports use signed 8-bit X/Y deltas and three buttons.
        self.button_bits = {
            ecodes.BTN_LEFT: 1 << 16,
            ecodes.BTN_RIGHT: 1 << 17,
            ecodes.BTN_MIDDLE: 1 << 18,
        }

        # USB_TYP=MOUSE (2), BLOCK_REPORTS=1 (bit 3).
        self.ocd.command(f"mww 0x{base + REG_STATUS:08x} 0xA")

    @staticmethod
    def _signed_byte(value):
        # Store the low 8 bits of a signed two's-complement delta.
        return value & 0xFF

    def handle_event(self, event):
        if event.type == ecodes.EV_REL:
            if event.code == ecodes.REL_X:
                self.dx += event.value
            elif event.code == ecodes.REL_Y:
                self.dy += event.value
        elif event.type == ecodes.EV_KEY and event.code in self.button_bits:
            bit = self.button_bits[event.code]
            if event.value == 1:
                self.buttons |= bit
            elif event.value == 0:
                self.buttons &= ~bit
        elif event.type == ecodes.EV_SYN and event.code == ecodes.SYN_REPORT:
            self.send_report()

    def send_report(self):
        # Split unusually large accumulated movement into signed-byte chunks.
        # A normal evdev SYN_REPORT will generally need just one report.
        had_motion = bool(self.dx or self.dy)
        while self.dx or self.dy:
            dx = max(-127, min(127, self.dx))
            dy = max(-127, min(127, self.dy))
            self.dx -= dx
            self.dy -= dy
            value = (
                self._signed_byte(dy)
                | (self._signed_byte(dx) << 8)
                | self.buttons
            )
            self.ocd.command(f"mww 0x{self.base + REG_MOUSE:08x} 0x{value:08x}")
            if self.verbose:
                print(f"mouse dx={dx} dy={dy} buttons=0x{self.buttons >> 16:01x}")

        # Button-only changes (and the initial all-released report) need a report.
        if not had_motion:
            self.ocd.command(
                f"mww 0x{self.base + REG_MOUSE:08x} 0x{self.buttons:08x}"
            )
            if self.verbose:
                print(f"mouse dx=0 dy=0 buttons=0x{self.buttons >> 16:01x}")

    def release_all(self):
        self.dx = 0
        self.dy = 0
        self.buttons = 0
        self.send_report()


def wait_for_openocd(openocd_cmd):
    """Start OpenOCD and wait until its Tcl server accepts connections."""
    process = subprocess.Popen(openocd_cmd)
    deadline = time.monotonic() + 15.0

    while True:
        if process.poll() is not None:
            raise RuntimeError(f"OpenOCD exited with status {process.returncode}")
        try:
            probe = socket.create_connection(("127.0.0.1", OPENOCD_TCL_PORT), timeout=0.5)
            probe.close()
            return process
        except OSError:
            if time.monotonic() >= deadline:
                process.terminate()
                raise RuntimeError("Timed out waiting for OpenOCD Tcl server")
            time.sleep(0.1)


def run_input_mode(openocd_cmd, keyboard_device, mouse_device,
                   keyboard_base, mouse_base, verbose):
    """Run keyboard and/or mouse injection over one OpenOCD Tcl connection."""
    if InputDevice is None:
        raise RuntimeError(
            "Missing dependency: install python-evdev (Arch: sudo pacman -S python-evdev)"
        )

    devices = []
    grabbed_devices = []
    ocd = None
    openocd = None
    keyboard = None
    mouse = None
    selector = selectors.DefaultSelector()
    physically_pressed = set()

    try:
        if keyboard_device:
            dev = InputDevice(keyboard_device)
            devices.append(("keyboard", dev))
            print(f"Using keyboard: {dev.path}: {dev.name}")
        if mouse_device:
            dev = InputDevice(mouse_device)
            devices.append(("mouse", dev))
            print(f"Using mouse: {dev.path}: {dev.name}")
            dev.grab()
            grabbed_devices.append(dev)
            print(f"Grabbed mouse exclusively")

        print("Starting OpenOCD...")
        openocd = wait_for_openocd(openocd_cmd)
        ocd = OpenOCDTcl()

        if keyboard_device:
            keyboard = KeyboardInjector(ocd, keyboard_base, verbose)
            keyboard.send_report()
        if mouse_device:
            mouse = MouseInjector(ocd, mouse_base, verbose)
            mouse.send_report()

        for kind, dev in devices:
            selector.register(dev.fd, selectors.EVENT_READ, (kind, dev))

        modes = " and ".join(kind for kind, _ in devices)
        print(f"Forwarding {modes} events. Press Ctrl-Alt-Esc or Ctrl-C to stop.")

        while True:
            for key, _ in selector.select():
                kind, dev = key.data
                for event in dev.read():
                    if kind == "keyboard":
                        if event.type != ecodes.EV_KEY:
                            continue
                        if event.value == 2:
                            continue
                        if event.value == 1:
                            physically_pressed.add(event.code)
                        else:
                            physically_pressed.discard(event.code)

                        ctrl_down = bool(physically_pressed & {
                            ecodes.KEY_LEFTCTRL, ecodes.KEY_RIGHTCTRL
                        })
                        alt_down = bool(physically_pressed & {
                            ecodes.KEY_LEFTALT, ecodes.KEY_RIGHTALT
                        })
                        esc_down = ecodes.KEY_ESC in physically_pressed
                        if ctrl_down and alt_down and esc_down:
                            print("\nEmergency exit: Ctrl-Alt-Esc.")
                            return
                        keyboard.handle_key(event.code, event.value)
                    else:
                        mouse.handle_event(event)

    except KeyboardInterrupt:
        print("\nStopping.")
    finally:
        selector.close()
        if keyboard is not None:
            try:
                keyboard.release_all()
            except Exception as exc:
                print(f"Warning: could not send final key-release report: {exc}", file=sys.stderr)
        if mouse is not None:
            try:
                mouse.release_all()
            except Exception as exc:
                print(f"Warning: could not send final mouse-release report: {exc}", file=sys.stderr)
        if ocd is not None:
            ocd.close()
        for dev in grabbed_devices:
            try:
                dev.ungrab()
            except OSError as exc:
                print(f"Warning: could not release device grab: {exc}", file=sys.stderr)
        for _, dev in devices:
            dev.close()
        if openocd is not None and openocd.poll() is None:
            openocd.terminate()
            try:
                openocd.wait(timeout=3)
            except subprocess.TimeoutExpired:
                openocd.kill()
                openocd.wait()


def print_devices() -> None:
    for path in list_devices():
        try:
            dev = InputDevice(path)
            caps = dev.capabilities()
            if ecodes.EV_KEY in caps or ecodes.EV_REL in caps:
                print(f"{path}: {dev.name}")
            dev.close()
        except OSError:
            pass


def parse_args():
    parser = argparse.ArgumentParser(description="Load and control BoxLambda target.")

    parser.add_argument(
        "-verilator",
        action="store_true",
        help="Connect to verilator model instead of FPGA.",
    )

    parser.add_argument(
        "-flash_bit",
        metavar="FLASH_BITSTREAM",
        type=Path,
        help="flash bitstream file. Ignored if -verilator flag is set.",
    )

    parser.add_argument(
        "-flash_boot",
        metavar="FLASH_BOOT_IMAGE",
        type=Path,
        help="flash bootloader image. Ignored if -verilator flag is set.",
    )

    parser.add_argument(
        "-flash_app",
        metavar="FLASH_APP_IMAGE",
        type=Path,
        help="flash application image. Ignored if -verilator flag is set.",
    )

    parser.add_argument(
        "-load_bit",
        metavar="LOAD_BITSTREAM",
        type=Path,
        help="Load bitstream file. Ignored if -verilator flag is set.",
    )

    parser.add_argument(
        "-reset",
        action="store_true",
        help="Reset the target before performing other actions.",
    )

    parser.add_argument(
        "-load_fs",
        metavar="LOAD_FS",
        type=Path,
        help="Upload directory as RAM filesystem image.",
    )

    parser.add_argument(
        "-dump_fs",
        metavar="DUMP_FS",
        type=Path,
        help="Dump RAM filesystem image to directory.",
    )

    parser.add_argument(
        "-load_app",
        metavar="LOAD_APP_IMAGE",
        type=Path,
        help="Load application image.",
    )

    parser.add_argument(
        "-run",
        action="store_true",
        help="Execute the application image.",
    )

    parser.add_argument(
        "-gdb",
        action="store_true",
        help="Wait for GDB to connect.",
    )

    parser.add_argument(
        "-wait_for_status",
        metavar="WAIT_FOR_STATUS",
        type=int,
        help="Wait for given status on target.",
    )

    parser.add_argument(
        "-keyboard",
        metavar="DEVICE",
        help="Forward keyboard input from an evdev device, e.g. /dev/input/event7.",
    )

    parser.add_argument(
        "-mouse",
        metavar="DEVICE",
        help="Forward mouse input from an evdev device to usb_hid_1, e.g. /dev/input/event8.",
    )

    parser.add_argument(
        "-mouse_base",
        type=lambda s: int(s, 0),
        default=DEFAULT_USB_HID_MOUSE_BASE,
        help="USB-HID mouse peripheral base address (default: usb_hid_1).",
    )

    parser.add_argument(
        "-list",
        action="store_true",
        help="list input devices and exit",
    )

    parser.add_argument(
        "-base",
        type=lambda s: int(s, 0),
        default=DEFAULT_USB_HID_BASE,
        help="USB-HID peripheral base address.",
    )

    parser.add_argument(
        "-verbose",
        action="store_true",
        help="Print injected keyboard and mouse reports.",
    )

    return parser.parse_args()


def validate_file(path: Path, label: str):
    if not path.exists():
        print(f"Error: {label} '{path}' does not exist.", file=sys.stderr)
        sys.exit(1)

    if not path.is_file():
        print(f"Error: {label} '{path}' is not a file.", file=sys.stderr)
        sys.exit(1)


def main():
    args = parse_args()

    if args.list:
        print_devices()
        return 0

    print("=== Target Control ===")

    # Lists of commands to execute.
    shell_cmd_lists_early = []
    openocd_cmd_list = []
    openfpga_cmd_list = []
    shell_cmd_lists_late = []

    if args.verilator:
        print("Connection to verilator model requested")
        openocd_cmd_list += ["-c", "set VERILATOR 1"]

    else:
        if args.flash_bit:
            validate_file(args.flash_bit, "Bitstream file")
            print(f"Flashing bitstream file: {args.flash_bit}")
            openfpga_cmd_list += ["-f", args.flash_bit]

        if args.flash_boot:
            validate_file(args.flash_boot, "Bootloader image")
            print(f"Flashing bootloader image: {args.flash_boot}")
            openfpga_cmd_list += ["-f", "-o", f"{0x500000}", args.flash_boot]

        if args.flash_app:
            validate_file(args.flash_app, "Application image")
            print(f"Flashing application image: {args.flash_app}")
            openfpga_cmd_list += ["-f", "-o", f"{0x600000}", args.flash_app]

        if args.load_bit:
            validate_file(args.load_bit, "Bitstream file")
            print(f"Loading bitstream file: {args.load_bit}")
            openfpga_cmd_list += [args.load_bit]

    if args.reset:
        print("Reset requested")
        openocd_cmd_list += ["-c", "set RESET 1"]

    if args.load_fs:
        print(f"Uploading dir as RAM disk: {args.load_fs}")
        shell_cmd_lists_early.append(["dd", "if=/dev/zero", "of=boxfs.img", "bs=1M", "count=1"])
        shell_cmd_lists_early.append(["mkfs.fat", "-S", "512", "boxfs.img"])

        files = [str(p) for p in Path(args.load_fs).glob("*")]
        shell_cmd_lists_early.append(["mcopy", "-i", "boxfs.img", "-s", *files, "::/"])
        openocd_cmd_list += ["-c", "set LOAD_FS boxfs.img"]

    if args.dump_fs:
        print(f"Dumping RAM disk to dir: {args.dump_fs}")
        shell_cmd_lists_early.append(["rm", "-f", f"{args.dump_fs}.img"])
        shell_cmd_lists_early.append(["rm", "-rf", args.dump_fs])

        openocd_cmd_list += ["-c", f"set DUMP_FS {args.dump_fs}.img"]

        shell_cmd_lists_late.append(["mkdir", args.dump_fs])
        shell_cmd_lists_late.append(
            ["mcopy", "-i", f"{args.dump_fs}.img", "-s", "::*", args.dump_fs]
        )

    if args.load_app:
        validate_file(args.load_app, "Application image")
        print(f"Loading application image: {args.load_app}")
        openocd_cmd_list += ["-c", f"set LOAD_APP {args.load_app}"]

    if args.run:
        print("Run requested")
        openocd_cmd_list += ["-c", "set RUN 1"]

    if args.gdb:
        print("Wait for GDB requested")
        openocd_cmd_list += ["-c", "set GDB 1"]

    if args.wait_for_status:
        print(f"Waiting for target status: {args.wait_for_status}")
        openocd_cmd_list += ["-c", f"set WAIT_FOR_STATUS {args.wait_for_status}"]

    if args.keyboard or args.mouse:
        if args.keyboard:
            print("Keyboard injection requested")
        if args.mouse:
            print("Mouse injection requested")
        openocd_cmd_list += ["-c", "set SERVE 1"]

    # Execute early shell commands.
    if shell_cmd_lists_early:
        for cmd_list in shell_cmd_lists_early:
            subprocess.run(["echo"] + cmd_list)
            subprocess.run(cmd_list, check=True)

    # Flash the FPGA if requested.
    if openfpga_cmd_list:
        openfpga_cmd_list = ["openFPGALoader", "-b", "arty_a7_100t"] + openfpga_cmd_list

        subprocess.run(["echo"] + openfpga_cmd_list)
        subprocess.run(openfpga_cmd_list, check=True)

    # Start OpenOCD, optionally with keyboard forwarding.
    if openocd_cmd_list:
        openocd_cmd_list = ["openocd"] + openocd_cmd_list + ["-f", OPENOCD_CFG]

        subprocess.run(["echo"] + openocd_cmd_list)

        if args.keyboard or args.mouse:
            try:
                run_input_mode(
                    openocd_cmd_list,
                    args.keyboard,
                    args.mouse,
                    args.base,
                    args.mouse_base,
                    args.verbose,
                )
            except (OSError, RuntimeError, ConnectionError, socket.timeout) as exc:
                print(f"Error: {exc}", file=sys.stderr)
                return 1
        else:
            subprocess.run(openocd_cmd_list, check=True)

    # Execute late shell commands.
    if shell_cmd_lists_late:
        for cmd_list in shell_cmd_lists_late:
            subprocess.run(["echo"] + cmd_list)
            subprocess.run(cmd_list, check=True)

    if not (openfpga_cmd_list or openocd_cmd_list):
        print("Nothing to do. Use -h for help.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
