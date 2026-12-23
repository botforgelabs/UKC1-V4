import SwiftUI
import CoreBluetooth
import CoreLocation
import CallKit
import Network

// MARK: - Streets, cut down to what the bike screen can hold

struct Way {
    let kind: Int                       // 0 water, 1 small street, 2 main road, 3 highway
    let pts: [(Double, Double)]         // latitude, longitude
}

enum StreetMap {
    static let maxPoints = 150          // same as MAXP in the Arduino sketch
    static let you = (x: 160.0, y: 120.0)
    static let size = (x: 319.0, y: 169.0)

    static func query(_ lat: Double, _ lon: Double) -> String {
        let roads = "^(motorway|trunk|primary|secondary|tertiary|motorway_link|trunk_link|primary_link|secondary_link|tertiary_link|unclassified|residential|living_street|pedestrian|cycleway|road)$"
        let around = "(around:600,\(lat),\(lon))"
        return "[out:json][timeout:20];(way\(around)[\"highway\"~\"\(roads)\"];way\(around)[\"waterway\"~\"^(river|canal)$\"];way\(around)[\"natural\"=\"coastline\"];);out geom;"
    }

    static func parse(_ data: Data) -> [Way]? {
        guard let json = try? JSONSerialization.jsonObject(with: data) as? [String: Any],
              let list = json["elements"] as? [[String: Any]] else { return nil }
        return list.compactMap { item -> Way? in
            guard let shape = item["geometry"] as? [[String: Double]] else { return nil }
            let tags = item["tags"] as? [String: String] ?? [:]
            var kind = 0
            if let road = tags["highway"] {
                let name = road.replacingOccurrences(of: "_link", with: "")
                if name == "motorway" || name == "trunk" { kind = 3 }
                else if name == "primary" || name == "secondary" || name == "tertiary" { kind = 2 }
                else { kind = 1 }
            }
            return Way(kind: kind, pts: shape.map { ($0["lat"] ?? 0, $0["lon"] ?? 0) })
        }
    }

    // Everything turned so the way you are riding is up, like a game minimap.
    static func messages(_ ways: [Way], lat: Double, lon: Double, heading: Double, scale: Double) -> [String] {
        let turn = heading * .pi / 180
        let co = cos(turn), si = sin(turn)
        let perLon = 111_320 * cos(lat * .pi / 180)
        var pieces: [(score: Double, kind: Int, pts: [(Int, Int)])] = []

        for way in ways {
            var xy: [(Double, Double)] = []
            for p in way.pts {
                let east = (p.1 - lon) * perLon * scale
                let north = (p.0 - lat) * 111_320 * scale
                xy.append((you.x + east * co - north * si, you.y - east * si - north * co))
            }
            var run: [(Double, Double)] = []
            func finish() {
                if let piece = tidy(run) {
                    let near = run.map { hypot($0.0 - you.x, $0.1 - you.y) }.min() ?? 0
                    let bonus: Double = way.kind == 1 ? 0 : 100
                    pieces.append((near - bonus, way.kind, piece))
                }
                run = []
            }
            for (a, b) in zip(xy, xy.dropFirst()) {
                guard let cut = clip(a, b) else { finish(); continue }
                if run.isEmpty { run.append(cut.0) }
                run.append(cut.1)
                if cut.leaves { finish() }
            }
            finish()
        }

        var codes: [String] = []
        for piece in pieces.sorted(by: { $0.score < $1.score }) where codes.count + piece.pts.count <= maxPoints {
            for (i, p) in piece.pts.enumerated() { codes.append(code(p.0, p.1, piece.kind, i == 0)) }
        }
        if codes.isEmpty { return [] }
        var lines = ["Z"]
        for i in stride(from: 0, to: codes.count, by: 10) {
            lines.append("R" + codes[i..<min(i + 10, codes.count)].joined())
        }
        return lines + ["Y"]
    }

    // the part of a line that is on the map, and whether it runs off the edge
    static func clip(_ a: (Double, Double), _ b: (Double, Double)) -> ((Double, Double), (Double, Double), leaves: Bool)? {
        let dx = b.0 - a.0, dy = b.1 - a.1
        var t0 = 0.0, t1 = 1.0
        let edges: [(Double, Double)] = [(-dx, a.0), (dx, size.x - a.0), (-dy, a.1), (dy, size.y - a.1)]
        for (p, q) in edges {
            if p == 0 { if q < 0 { return nil } }
            else if p < 0 { t0 = max(t0, q / p) }
            else { t1 = min(t1, q / p) }
        }
        if t0 >= t1 { return nil }
        return ((a.0 + t0 * dx, a.1 + t0 * dy), (a.0 + t1 * dx, a.1 + t1 * dy), leaves: t1 < 1)
    }

    // drop points that don't change the shape
    static func tidy(_ run: [(Double, Double)]) -> [(Int, Int)]? {
        guard run.count > 1 else { return nil }
        var keep = Set([0, run.count - 1])
        var jobs = [(0, run.count - 1)]
        while let (i, j) = jobs.popLast() {
            if j - i < 2 { continue }
            let a = run[i], b = run[j]
            let long = hypot(b.0 - a.0, b.1 - a.1)
            var worst = 0.0, at = i
            for k in (i + 1)..<j {
                let p = run[k]
                let off = long < 0.5 ? hypot(p.0 - a.0, p.1 - a.1)
                    : abs((b.0 - a.0) * (a.1 - p.1) - (a.0 - p.0) * (b.1 - a.1)) / long
                if off > worst { worst = off; at = k }
            }
            if worst > 1.3 { keep.insert(at); jobs.append((i, at)); jobs.append((at, j)) }
        }
        var out: [(Int, Int)] = []
        for k in keep.sorted() {
            let p = (Int(run[k].0.rounded()), Int(run[k].1.rounded()))
            if let last = out.last, last == p { continue }
            out.append(p)
        }
        return out.count > 1 ? out : nil
    }

    // one point = 4 letters, with a small check so the Arduino can skip damaged ones
    static func code(_ x: Int, _ y: Int, _ kind: Int, _ start: Bool) -> String {
        let flags = (x >> 8) | kind << 1 | (start ? 8 : 0)
        let bits = (x & 255) | y << 8 | flags << 16
        let a = bits & 63, b = bits >> 6 & 63, c = bits >> 12 & 63, top = bits >> 18 & 3
        let check = (a + b * 3 + c * 5 + top * 7) & 15
        return String(decoding: [a, b, c, top | check << 2].map { UInt8($0 + 48) }, as: UTF8.self)
    }
}

// MARK: - Lets the iPhone's Shortcuts app hand messages to this app

final class Inbox {
    enum Result { case wait, bad, note(String, String) }
    private var listener: NWListener?
    private let got: (String, String) -> Void

    init(_ got: @escaping (String, String) -> Void) { self.got = got; start() }

    func start() {
        listener?.cancel()
        let how = NWParameters.tcp
        how.requiredInterfaceType = .loopback          // only this phone can reach it
        how.allowLocalEndpointReuse = true
        listener = try? NWListener(using: how, on: 8765)
        listener?.newConnectionHandler = { [weak self] c in
            c.start(queue: .main)
            self?.read(c, Data())
        }
        listener?.start(queue: .main)
    }

    private func read(_ c: NWConnection, _ before: Data) {
        c.receive(minimumIncompleteLength: 1, maximumLength: 65_536) { [weak self] data, _, done, error in
            guard let self else { c.cancel(); return }
            let all = before + (data ?? Data())
            switch Inbox.parse(all) {
            case .wait:
                if done || error != nil || all.count > 100_000 { c.cancel() } else { self.read(c, all) }
            case .bad: self.reply(c, "400 Bad Request", "No message found")
            case .note(let from, let text): self.got(from, text); self.reply(c, "200 OK", "Sent to Bike Dash")
            }
        }
    }

    private func reply(_ c: NWConnection, _ code: String, _ text: String) {
        let answer = "HTTP/1.1 \(code)\r\nContent-Type: text/plain\r\nContent-Length: \(text.utf8.count)\r\nConnection: close\r\n\r\n\(text)"
        c.send(content: Data(answer.utf8), completion: .contentProcessed { _ in c.cancel() })
    }

    static func parse(_ data: Data) -> Result {
        guard let end = data.range(of: Data("\r\n\r\n".utf8)) else { return .wait }
        let head = String(decoding: data[data.startIndex..<end.lowerBound], as: UTF8.self).components(separatedBy: "\r\n")
        var need = 0
        for h in head where h.lowercased().hasPrefix("content-length:") {
            need = Int(h.dropFirst(15).trimmingCharacters(in: .whitespaces)) ?? 0
        }
        let body = Data(data[end.upperBound...])
        if body.count < need { return .wait }
        var from = "", text = ""
        if need > 0, let json = try? JSONSerialization.jsonObject(with: body) as? [String: Any] {
            from = json["from"] as? String ?? ""
            text = json["msg"] as? String ?? ""
        } else {
            let words = head[0].components(separatedBy: " ")
            let items = words.count > 1 ? URLComponents(string: words[1])?.queryItems ?? [] : []
            from = items.first { $0.name == "from" }?.value ?? ""
            text = items.first { $0.name == "msg" }?.value ?? ""
        }
        return from.isEmpty && text.isEmpty ? .bad : .note(from, text)
    }
}

func plain(_ s: String, _ max: Int) -> String {       // the screen only has plain letters
    let swaps = ["\u{2019}": "'", "\u{2018}": "'", "\u{201C}": "\"", "\u{201D}": "\"", "\u{2013}": "-", "\u{2014}": "-", "\u{2026}": "...", "|": "/"]
    var t = s
    for (a, b) in swaps { t = t.replacingOccurrences(of: a, with: b) }
    t = t.folding(options: .diacriticInsensitive, locale: nil)
    t = t.components(separatedBy: .whitespacesAndNewlines).filter { !$0.isEmpty }.joined(separator: " ")
    let ok = t.unicodeScalars.filter { $0.value >= 32 && $0.value < 127 }
    return String(String(String.UnicodeScalarView(ok)).trimmingCharacters(in: .whitespaces).prefix(max))
}

// MARK: - Bluetooth, GPS and calls

final class Bike: NSObject, ObservableObject, CBCentralManagerDelegate, CBPeripheralDelegate, CLLocationManagerDelegate, CXCallObserverDelegate {
    @Published var useGPS = true
    @Published var found: [CBPeripheral] = []
    @Published var status = "Not connected"
    @Published var connected = false
    @Published var gpsInfo = "GPS: waiting"
    @Published var mapInfo = "Map: waiting for GPS"
    @Published var lastNote = "None yet"

    private let loc = CLLocationManager()
    private let geo = CLGeocoder()
    private let calls = CXCallObserver()
    private var rang = Set<UUID>()
    private var inbox: Inbox?
    private var central: CBCentralManager!
    private var device: CBPeripheral?
    private var pipe: CBCharacteristic?

    private var state: [String: String] = ["B": "80", "W": "-1"]   // sent again on every connection
    private var queue: [String: String] = [:]                      // newest value wins
    private var notes: [String] = []
    private var mapLines: [String] = []
    private var out = Data()
    private var mapRest = Date.distantPast

    private var ways: [Way] = []
    private var fetched: CLLocation?
    private var loading = false
    private var server = 0
    private var here: CLLocation?
    private var heading = 0.0
    private var drawn: CLLocation?
    private var drawnHeading = 0.0
    private var drawnAt = Date.distantPast
    private var lastLookup = Date.distantPast
    private let clock = DateFormatter()

    override init() {
        super.init()
        clock.dateFormat = "HH:mm"
        central = CBCentralManager(delegate: self, queue: .main)
        calls.setDelegate(self, queue: .main)
        inbox = Inbox { [weak self] from, text in self?.note(from, text) }
        loc.delegate = self
        loc.desiredAccuracy = kCLLocationAccuracyBest
        loc.pausesLocationUpdatesAutomatically = false
        let modes = Bundle.main.object(forInfoDictionaryKey: "UIBackgroundModes") as? [String] ?? []
        if modes.contains("location") { loc.allowsBackgroundLocationUpdates = true }   // keeps going with the phone locked
        loc.requestWhenInUseAuthorization()
        loc.startUpdatingLocation()
        Timer.scheduledTimer(withTimeInterval: 0.03, repeats: true) { [weak self] _ in self?.flush() }
        Timer.scheduledTimer(withTimeInterval: 1, repeats: true) { [weak self] _ in self?.heartbeat() }
    }

    func send(_ key: String, _ value: String) {
        queue[key] = value
        if "BWMU".contains(key) { state[key] = value }
    }

    func note(_ from: String, _ text: String) {
        let who = plain(from, 16), what = plain(text, 39)
        let line = (who.isEmpty ? "Message" : who) + "|" + (what.isEmpty ? "(no text)" : what)
        lastNote = line.replacingOccurrences(of: "|", with: ": ")
        notes.append("N" + line)
        if notes.count > 3 { notes.removeFirst() }
    }

    func resendMap() { drawn = nil; mapLines = []; if ways.isEmpty { fetched = nil } }
    func wake() { inbox?.start() }

    // The module only manages 960 letters a second, so send small steady pieces.
    private func flush() {
        guard let d = device, let c = pipe else { return }
        if out.isEmpty {
            let text: String
            if !notes.isEmpty { text = notes.removeFirst() }
            else if let item = queue.first { queue[item.key] = nil; text = item.key + item.value }
            else if !mapLines.isEmpty && Date() > mapRest {
                text = mapLines.removeFirst()
                if mapLines.isEmpty { mapRest = Date().addingTimeInterval(1) }     // time to draw
            }
            else { return }
            out = Data((text + "\n").utf8)
        }
        let piece = Data(out.prefix(20))
        out = Data(out.dropFirst(20))
        d.writeValue(piece, for: c, type: c.properties.contains(.writeWithoutResponse) ? .withoutResponse : .withResponse)
    }

    private func heartbeat() {
        send("O", clock.string(from: Date()))
        guard let h = here else { send("G", "0"); return }
        let a = h.horizontalAccuracy
        send("G", a < 0 ? "0" : a < 10 ? "4" : a < 25 ? "3" : a < 60 ? "2" : "1")
        if !loading && (fetched == nil || h.distance(from: fetched!) > 200) { fetch(h) }
        guard pipe != nil, mapLines.isEmpty, !ways.isEmpty else { return }
        var turned = abs(heading - drawnHeading)
        if turned > 180 { turned = 360 - turned }
        if drawn == nil || h.distance(from: drawn!) > 20 || turned > 20 || Date().timeIntervalSince(drawnAt) > 30 { redraw(h) }
    }

    private func redraw(_ h: CLLocation) {
        drawn = h
        drawnAt = Date()
        drawnHeading = heading
        let fast = h.speed * 3.6 > 45                    // zoom out when riding fast
        mapLines = StreetMap.messages(ways, lat: h.coordinate.latitude, lon: h.coordinate.longitude,
                                      heading: heading, scale: fast ? 0.4 : 0.6)
        mapInfo = mapLines.isEmpty ? "Map: no streets near you" : "Map: sent \(clock.string(from: Date())), \(ways.count) streets loaded"
        if !mapLines.isEmpty { send("D", String(Int(heading))) }
    }

    // real streets from OpenStreetMap
    private func fetch(_ h: CLLocation) {
        fetched = h
        loading = true
        mapInfo = "Map: downloading streets..."
        let servers = ["https://overpass-api.de/api/interpreter", "https://overpass.kumi.systems/api/interpreter"]
        var url = URLComponents(string: servers[server % servers.count])!
        url.queryItems = [URLQueryItem(name: "data", value: StreetMap.query(h.coordinate.latitude, h.coordinate.longitude))]
        var req = URLRequest(url: url.url!)
        req.timeoutInterval = 25
        req.setValue("BikeDash/1.0", forHTTPHeaderField: "User-Agent")
        URLSession.shared.dataTask(with: req) { [weak self] data, response, _ in
            let code = (response as? HTTPURLResponse)?.statusCode ?? 0
            let parsed = data.flatMap { StreetMap.parse($0) }
            DispatchQueue.main.async {
                guard let self else { return }
                self.loading = false
                if let parsed {
                    self.ways = parsed
                    self.drawn = nil
                    self.mapInfo = parsed.isEmpty ? "Map: no streets near you" : "Map: \(parsed.count) streets loaded"
                } else {
                    self.server += 1
                    self.mapInfo = "Map: download failed (\(code)), trying again soon"
                    DispatchQueue.main.asyncAfter(deadline: .now() + 15) { self.fetched = nil }
                }
            }
        }.resume()
    }

    func locationManagerDidChangeAuthorization(_ m: CLLocationManager) {
        switch m.authorizationStatus {
        case .denied, .restricted: gpsInfo = "GPS: blocked. Turn on Location for Bike Dash in iPhone Settings"
        case .notDetermined: gpsInfo = "GPS: waiting for you to allow location"
        default: gpsInfo = "GPS: searching"; m.startUpdatingLocation()
        }
    }
    func locationManager(_ m: CLLocationManager, didFailWithError error: Error) { }

    func locationManager(_ m: CLLocationManager, didUpdateLocations all: [CLLocation]) {
        guard let now = all.last else { return }
        here = now
        gpsInfo = "GPS: good to \(Int(max(now.horizontalAccuracy, 0))) m"
        if now.course >= 0 && now.speed > 1 { heading = now.course }
        if useGPS { send("S", String(Int((max(now.speed, 0) * 3.6).rounded()))) }
        if Date().timeIntervalSince(lastLookup) > 5 {
            lastLookup = Date()
            geo.reverseGeocodeLocation(now) { [weak self] places, _ in
                guard let self, let p = places?.first else { return }
                self.send("A", plain(p.thoroughfare ?? p.name ?? "Unknown road", 23))
            }
        }
    }

    // iOS says that a call is coming in, but not who it is
    func callObserver(_ o: CXCallObserver, callChanged call: CXCall) {
        if call.isOutgoing || call.hasConnected || call.hasEnded || rang.contains(call.uuid) { return }
        rang.insert(call.uuid)
        note("Phone", "Incoming call")
    }

    func scan() {
        guard central.state == .poweredOn else { status = "Turn Bluetooth on"; return }
        found = []
        status = "Searching..."
        central.scanForPeripherals(withServices: nil)
    }

    func connect(_ p: CBPeripheral) {
        central.stopScan()
        if let old = device, old != p { central.cancelPeripheralConnection(old) }
        device = p
        p.delegate = self
        status = "Connecting..."
        central.connect(p)
    }

    func centralManagerDidUpdateState(_ c: CBCentralManager) {
        if c.state == .poweredOn { scan() } else { pipe = nil; connected = false; status = "Turn Bluetooth on" }
    }
    func centralManager(_ c: CBCentralManager, didDiscover p: CBPeripheral, advertisementData: [String: Any], rssi: NSNumber) {
        if p.name != nil && !found.contains(p) { found.append(p) }
    }
    func centralManager(_ c: CBCentralManager, didConnect p: CBPeripheral) {
        p.discoverServices([CBUUID(string: "FFE0")])
    }
    func centralManager(_ c: CBCentralManager, didFailToConnect p: CBPeripheral, error: Error?) {
        status = "Could not connect"
    }
    func centralManager(_ c: CBCentralManager, didDisconnectPeripheral p: CBPeripheral, error: Error?) {
        guard p == device else { return }
        pipe = nil
        connected = false
        status = "Lost connection, reconnecting..."
        c.connect(p)
    }
    func peripheral(_ p: CBPeripheral, didDiscoverServices error: Error?) {
        guard let s = p.services?.first else { status = "Wrong device, pick another"; return }
        p.discoverCharacteristics([CBUUID(string: "FFE1")], for: s)
    }
    func peripheral(_ p: CBPeripheral, didDiscoverCharacteristicsFor s: CBService, error: Error?) {
        guard let c = s.characteristics?.first else { status = "Wrong device, pick another"; return }
        out = Data("\n".utf8)                            // clears any half-sent line
        queue.merge(state) { new, _ in new }
        resendMap()
        pipe = c
        connected = true
        status = "Connected to \(p.name ?? "module")"
    }
}

// MARK: - Screen

struct ContentView: View {
    @StateObject var bike = Bike()
    @Environment(\.scenePhase) var phase
    @State var speed = 0.0
    @State var estimate = true
    @State var watts = 0.0
    @State var battery = 80.0
    @State var mode = 1
    @State var units = 0
    @State var from = "Sam"
    @State var message = "Where are you?"

    func slider(_ title: String, _ value: Binding<Double>, _ range: ClosedRange<Double>, _ step: Double, _ key: String) -> some View {
        VStack(alignment: .leading) {
            Text("\(title): \(Int(value.wrappedValue))")
            Slider(value: Binding(get: { value.wrappedValue },
                                  set: { value.wrappedValue = $0; bike.send(key, String(Int($0))) }),
                   in: range, step: step)
        }
    }

    func picker(_ title: String, _ value: Binding<Int>, _ options: [(Int, String)], _ key: String) -> some View {
        Picker(title, selection: Binding(get: { value.wrappedValue },
                                         set: { value.wrappedValue = $0; bike.send(key, String($0)) })) {
            ForEach(options, id: \.0) { Text($0.1).tag($0.0) }
        }
    }

    var body: some View {
        NavigationStack {
            Form {
                Section(bike.status) {
                    Button("Search for module") { bike.scan() }
                    if !bike.connected {
                        ForEach(bike.found, id: \.identifier) { p in
                            Button(p.name ?? "") { bike.connect(p) }
                        }
                    }
                }
                Section("Ride") {
                    Toggle("Use phone GPS speed", isOn: $bike.useGPS)
                    if !bike.useGPS { slider("Test speed km/h", $speed, 0...120, 1, "S") }
                    Toggle("Estimate watts from speed", isOn: Binding(
                        get: { estimate },
                        set: { estimate = $0; bike.send("W", $0 ? "-1" : String(Int(watts))) }))
                    if !estimate { slider("Test watts", $watts, 0...3000, 50, "W") }
                    slider("Battery %", $battery, 0...100, 1, "B")
                    picker("Mode", $mode, [(1, "1"), (2, "2"), (3, "3"), (4, "4"), (5, "5")], "M")
                    picker("Units", $units, [(0, "km/h"), (1, "mph")], "U")
                }
                Section("Map") {
                    Text(bike.gpsInfo)
                    Text(bike.mapInfo)
                    Button("Resend map") { bike.resendMap() }
                }
                Section("Notifications") {
                    Text("Last one: " + bike.lastNote)
                    TextField("From", text: $from)
                    TextField("Message", text: $message)
                    Button("Send test notification") { bike.note(from, message) }
                }
            }
            .navigationTitle("Bike Dash")
            .onAppear { UIApplication.shared.isIdleTimerDisabled = true }
            .onChange(of: phase) { p in if p == .active { bike.wake() } }
        }
        .preferredColorScheme(.dark)
    }
}

@main
struct DashApp: App {
    var body: some Scene { WindowGroup { ContentView() } }
}
