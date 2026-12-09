# PascalSCADA 0.x — A multiplatform SCADA framework for Lazarus

PascalSCADA is a visual SCADA/HMI framework for **Lazarus and Free Pascal**.
It lets you build a supervisory application without writing communication code:
drop a **port component** and a **protocol driver** on a form, bind **tags** to
PLC variables, and connect buttons, sliders, gauges and animations to those
tags. Everything is also available from code when you need finer control.

> **Project status.** This is the working 0.x branch, not a finished rewrite.
> A clean-room rewrite is under development at
> <https://github.com/fluisgirardi/pascalscada>. Some recently added drivers —
> in particular the CODESYS V3 symbol driver — are still marked as
> **test-stage**; see [Experimental drivers](#experimental-drivers) below.
> The trend curve viewer (`THMITrendViewer`) and its configuration dialog have
> completed testing and are ready for production; see
> [Trend curve viewer](#trend-curve-viewer).

## Features

- **Code-free setup at design time.** Ports, drivers and tags are components;
  property editors and Tag Builders generate the repetitive declarations.
- **Wide protocol coverage.** Modbus RTU/TCP, Siemens S7 (ISO-on-TCP and
  S7comm+), Mitsubishi Melsec TCP, Delta, Inovance/H5U, Xinje, LGX, IBox,
  West ASCII, OPC UA, MQTT and the CODESYS V3 symbol protocol.
- **One tag model for every protocol.** `TPLCTagNumber`, `TPLCBlock`,
  `TPLCString`, `TPLCStruct`, `TTagBit` and `TNumericExprTag` work the same way
  regardless of the underlying driver.
- **HMI component library.** Numeric and string displays, gauges, buttons,
  sliders, alarms, recipe controls, security/user management and trend curves
  (`THMITrendViewer`, test stage).
- **Utilities.** Linear scaling, tag queues, a protocol logger, network
  mutexes and an OPC UA server.
- **Driver redundancy.** Several processes or machines run the same drivers;
  one master talks to the device and the others follow it and take over when
  it fails (`Redundancy` property of every driver, `TRedundancyManager` between
  machines).
- **Cross-platform.** The runtime units are written in Object Pascal for FPC
  and Lazarus; individual drivers may have platform restrictions (noted in
  their documentation).

## Architecture

A PascalSCADA application has three layers:

```
  HMI controls (buttons, gauges, animations)
            |
          Tags  -- TPLCTagNumber, TPLCBlock, TPLCString, ...
            |
    Protocol driver -- Modbus, S7, MQTT, CODESYS, ...
            |
      Port component -- TSerialPortDriver, TTCP_UDPPort (when required)
            |
          PLC / device
```

A tag holds a value, an address and a refresh policy. The protocol driver
translates tag addresses into device requests and caches the answers. The port
component owns the physical connection (serial line or TCP/UDP socket) for
drivers that need one.

Some drivers manage their own connection and must **not** be connected to a
port component: `TMQTTDriver` opens a TCP connection to an MQTT broker, and
`TCodesysSymbolDriver` opens its own TCP/channel session to a CODESYS runtime.
For Modbus TCP, S7, Melsec, the H5U tag driver and others, a `TTCP_UDPPort` is
required.

## Components

### Ports

| Component | Purpose |
| --- | --- |
| `TSerialPortDriver` | Serial (RS-232/RS-485) port, used by RTU drivers |
| `TTCP_UDPPort` | TCP or UDP client socket, used by most Ethernet drivers |

### Protocol drivers

| Component | Protocol / device |
| --- | --- |
| `TModBusRTUDriver`, `TModBusTCPDriver` | Modbus RTU and Modbus TCP |
| `TWestASCIIDriver` | West instruments, ASCII protocol |
| `TIBoxDriver` | IBox controllers |
| `TISOTCPDriver` | Siemens S7 over ISO-on-TCP (RFC 1006) |
| `TS7CommPlusDriver` | Siemens S7comm+ (modern S7-1200/1500) |
| `TMelsecTCPDriver` | Mitsubishi Melsec TCP |
| `TXinJETCPDriver` | Xinje PLCs over TCP |
| `TDeltaTCPDriver` | Delta PLCs (including the AS series) over TCP |
| `TInovanceTCPDriver` | Inovance PLCs over TCP |
| `TH5UTagTCPDriver` | Inovance H5U variable-area access (port 12939) |
| `TLGXDriver` | LG PLCs over TCP |
| `TOPCUADriver` | OPC UA client |
| `TMQTTDriver` | MQTT 3.1.1 client (broker connection is built in) |
| `TCodesysSymbolDriver` | CODESYS V3 symbol protocol on TCP 11740 (test-stage) |

### Tags

`TPLCTagNumber` (single numeric value), `TPLCBlock` (array/block),
`TPLCBlockElement` (one element of a block), `TPLCString`, `TPLCStruct`,
`TPLCStructItem`, `TTagBit` (one bit of a numeric tag) and
`TNumericExprTag` (a value computed from an expression).

### Utilities and services

`TScalesQueue`, `TLinearScaleProcessor`, `TUserScale`, `TMutexServer`,
`TMutexClient`, `TpSCADALogger`, `TOPCUAServer`, `TRedundancyManager`, plus the HMI and recipe
control libraries.

## Installation

1. Install Lazarus/Free Pascal.
2. Open `pascalscada.lpk` in Lazarus and build/install it (runtime package).
3. Open `pascalscada_dsng.lpk` and build/install it (design-time package;
   registers the components, property editors and Tag Builders).
4. Optional packages: `pascalscada_hmi.lpk` (HMI controls),
   `pascalscada_db.lpk` (database connection), `pascalscada_full.lpk`
   (everything), `pascalscada_common.lpk` and
   `pascalscada_externallibs_hmi.lpk`.
5. Rebuild the IDE if the components do not appear in the palette.

From the command line, `lazbuild pascalscada.lpk` and
`lazbuild pascalscada_dsng.lpk` compile the packages; an IDE rebuild with
`lazbuild --build-ide=` is needed after changing design-time code.

## Quick start

1. Drop a `TTCP_UDPPort` on the form, set `Host`, `Port` and `PortType`.
2. Drop a protocol driver (for example `TModBusTCPDriver`) and set its
   `CommunicationPort` to that port component.
3. Drop a `TPLCTagNumber`, set its `ProtocolDriver` to the driver and fill in
   the address required by that protocol (for example `LongAddress`,
   `MemAddress` / `MemReadFunction`, or a symbol path).
4. Set `Active := True` on the driver and `AutoRead := True` on the tag; the
   tag value now follows the PLC value.
5. Bind an HMI control to the tag, or read `Tag.Value` from code.

A minimal code-only example:

```pascal
uses PLCTagNumber, ModBusTCP, tcp_udpport, commtypes;

var
  Port: TTCP_UDPPort;
  Driver: TModBusTCPDriver;
  Tag: TPLCTagNumber;
begin
  Port := TTCP_UDPPort.Create(nil);
  Driver := TModBusTCPDriver.Create(nil);
  Tag := TPLCTagNumber.Create(nil);
  try
    Port.Host := '192.168.1.30';
    Port.Port := 502;
    Port.PortType := ptTCP;
    Driver.CommunicationPort := Port;
    Driver.Active := True;

    Tag.ProtocolDriver := Driver;   // registers the tag with the driver
    Tag.PLCStation := 1;
    Tag.MemAddress := 0;
    Tag.MemReadFunction := 3;
    Tag.UpdateTime := 500;
    Writeln(Tag.Value);
  finally
    Tag.Free;
    Driver.Free;
    Port.Free;
  end;
end;
```

## Design-time Tag Builders

Two drivers ship with a wizard that creates tags from a real PLC variable
table, avoiding manual transcription of addresses:

- **H5U Tag Builder** — right-click `TH5UTagTCPDriver`, choose *Tag Builder*,
  select the CSV exported by AutoShop (GBK encoded). The wizard reads
  variable names, addresses and types, creates `TPLCTagNumber` /
  `TPLCBlock` components and binds them to the driver. The command-line
  converter `tools/autoshop_import.py` remains available as a fallback.
- **CODESYS Tag Builder** — imports a CODESYS `Symbolconfiguration` XML and
  creates tags with full symbol paths and explicit IEC types.

## Documentation and examples

- Website and "How to use" pages: <https://www.pascalscada.com>. Markdown
  sources live in `docs/site/en/` and `docs/site/pb/`.
- A detailed **Chinese user manual** (covering the drivers, the Tag Builders,
  the CODESYS V3 protocol and chapter 33 on the trend curve viewer) is
  distributed separately from this repository.
- Trend curve viewer documentation (in-repo): `docs/trend_viewer_en.md`.
- Driver redundancy: `docs/site/en/driver-redundancy.md` (example
  `laz_redundancy`).
- Ready-to-open Lazarus projects live in `examples/`, including
  `laz_modbus_tcp_example`, `laz_mqtt_console`, `laz_opcua_client`,
  `laz_s7commplus_structitems_gui`, `laz_linear_scalling` and many more.
- To write a new driver, start from `docs/site/en/writing-a-protocol-driver.md`.

## Experimental drivers

`TCodesysSymbolDriver` implements the private CODESYS V3 symbol protocol on
TCP port 11740 without OPC UA or a vendor DLL. It has been calibrated against
real traffic from a CODESYS Control Win V3 runtime and verified end-to-end
for BOOL, INT, REAL and LREAL, but:

- only runtimes that allow **anonymous / no-password** access are supported;
- only one runtime version has been exercised;
- LINT, ULINT, STRING and WSTRING are not yet verified.

Keep the test-stage label in mind and do not use this driver in production
until wider coverage is confirmed.

## Trend curve viewer

`THMITrendViewer` and `THMITagArchive` add live trends and SQLite-backed
history playback. Testing is complete (2026-12-07) and the components are
**ready for production**. Early snapshots are tagged `trendviewer-test-stage`.

- The chart is driven by a per-curve point collection: each sample appends
  `(Now, Value)`, and the X-axis marks are bound to that same collection, so
  every time label corresponds to a real sample instead of an evenly spaced
  tick.
- `SampleInterval` (ms) is the acquisition period, `TimeRange` (ms) is the
  chart refresh period, and `MaxPoints` caps each collection with FIFO
  overwrite. These three are independent.
- `MaxPoints` limits only the in-memory chart collection. The SQLite archive
  (`THMITagArchive`) grows without bound by default. Set `RetentionDays = N`
  to keep just the last N days — the component deletes older rows
  automatically (once at startup, then at most once per hour) — and/or
  `MaxRowsPerTag = N` to keep only the newest N rows per tag. Both default to
  0 (disabled), so existing projects behave exactly as before. `PurgeNow`
  cleans immediately; `PurgeNow(True)` also runs SQLite `VACUUM` to return
  freed pages to disk. `LastPurgeInfo` / `LastError` report the result. With
  retention enabled SQLite reuses freed pages, so the file stops growing; it
  only shrinks when `VACUUM` is run.
- The Y axis is controlled by `AutoAxis` (default `True`, auto-scale to the
  data), `AxisMin` (default 0) and `AxisMax` (default 100, used only when
  `AutoAxis=False`). An invalid range (`AxisMax <= AxisMin`) falls back to
  auto-scale instead of locking the chart to TAChart's `-1..1` degenerate
  extent. These three can also be edited in the configuration dialog and are saved
  to / restored from the INI.
- Curves can be configured with **no code**: at design time through the
  published `Curves` collection, or at runtime through the
  configuration dialog (multi-select/batch add, custom colors, point styles,
  apply-to-all, save/load INI). `AutoLoadConfig` restores the saved INI at
  startup.
- The toolbar uses five 24x24 icon buttons (no text captions, hover hints):
  green play = live mode, clock = history mode, gear = curve configuration,
  green down-arrow = export CSV, red "PDF" = save the current chart as a PDF.
  Saving/reloading the curve configuration is done from the configuration
  dialog (gear button), which offers "save / save as / load / open" for the INI
  file; the duplicate save/reload buttons have been removed from the toolbar.
  The icons are drawn in code from a 16-unit
  base grid into a 24x24 `TImageList` at runtime (redrawn, not stretched, so
  edges stay sharp), so no external image files are required. The whole top bar
  has one shared 38px height and every control is placed at
  `(bar height - control height) / 2`, so the icons and the date/time pickers
  are vertically centered on the same line.
- History queries are available directly from the toolbar: the start/end
  fields are dropdown date/time pickers (seconds included), next to the
  "Last 5 min" / "Last 1 hour" shortcuts and "Query >>" button
  (`ShowHistoryBar=False` hides them). The same controls are also in the
  configuration dialog. This adds a dependency on Lazarus' DateTimeCtrls
  package in `pascalscada_hmi.lpk`.
- **Seamless live/history switching**: each curve keeps two independent
  collections — the live acquisition collection (`Source`) and a
  history/frozen collection (`HistSource`). Switching mode only re-binds the
  series' data source; nothing is copied or cleared. Clicking the clock button
  **freezes the chart on the frame you were looking at** (a snapshot of the
  live collection) without querying the archive, while acquisition keeps
  running in the background. Clicking "Query >>" then replaces the display with
  archive rows. Clicking the play button switches back to the live collection,
  which already contains every sample taken while you were in history mode —
  so the curve is **continuous, with no gap** when you return. The archive
  component has its own timer and keeps writing regardless of the viewer's mode.
  While staying in history mode the live collection is still trimmed to
  `MaxPoints` (FIFO), so it cannot grow without bound.
- In history mode the chart has mouse interaction (TAChart toolset, enabled
  only in history mode): mouse wheel zooms the time axis around the cursor
  (up = zoom in, ~20% per notch), left-drag zooms to a selection rectangle,
  right-drag pans horizontally, and double-click restores the full query
  range. Only the X (time) axis is zoomed/panned — Y-axis ticks stay unchanged.
  These gestures change the current view only; they do not re-query the
  archive, so use the start/end pickers + "Query >>" to see other time ranges.
  A new query or `ZoomTo` restores the full data range, and switching back to
  live mode clears any history zoom.
- Export and save are separate, non-conflicting actions: the green down-arrow
  calls `ExportCSV` (curve **data** → UTF-8 CSV), while `SaveConfig` (curve
  **configuration** → INI) is called from the configuration dialog's
  "save / save as" buttons or directly from code. Defaults are
  `<exe>.trend.csv` and `<exe>.trend.ini`, so one never overwrites the other.
  `ExportCSV` now exports the data currently shown by each curve in **both**
  modes (live samples, the frozen snapshot, or the last history query — always
  the collection the series is currently bound to): a Save-As dialog picks the
  target, timestamps from all
  curves are merged into one column (1.5 ms tolerance, missing values blank),
  numbers always use a dot decimal separator, and a UTF-8 BOM keeps non-ASCII
  titles readable in Excel. A status-bar line plus a result dialog confirm the
  export (the config dialog reports save/load results in its info bar); calling
  `ExportCSV('out.csv')` from code skips the dialogs for batch use.
- The red PDF button (`ExportPDF`) saves the **currently displayed chart** —
  axes, ticks, legend and curves, including any history zoom — as a one-page
  PDF. A Save-As dialog picks the filename; the chart is rendered with
  `TChart.SaveToImage` and embedded losslessly (zlib / FlateDecode), so no PDF
  component package or external tool is required. A small ASCII header line
  records mode, time and curve count (the chart labels come from the rendered
  chart bitmap itself). `ExportPDF('out.pdf')` from code skips the dialogs.
- Documentation: `docs/trend_viewer_en.md`.

Y-axis resolution is configurable through `AxisStep` (tick interval; 0 = auto)
and `AxisDecimals` (label decimals; -1 = auto) — both available in the
object inspector, the configuration dialog and the INI file.

Known limits: no extreme long-run / many-curve stress test (self-test at your
own scale); history mode needs `sqlite3.dll` next to the application exe only
(the IDE itself does not need it — `pascalscada_hmi.lpk` has no `sqlite3laz`
dependency); INI writes can fail on restricted directories (the dialog reports
the error), and whether the saved config is auto-loaded at startup is governed
by `AutoLoadConfig` (default False). See chapter 33 of the user manual.

## License

PascalSCADA is distributed under a **modified LGPL**. See
`LICENSE.modifiedLGPL.txt` and `LICENSE.txt`. You may link the library into
applications for any purpose; only the included library code must remain
under the LGPL terms.

## Contributing

Improvements are welcome. Please open an issue describing the change and
attach a patch or a pull request. When adding a driver, include an example
project and documentation for the addressing model.

## Contact

Fabio Luis Girardi — fabio at pascalscada.com
