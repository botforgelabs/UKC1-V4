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

// One square of the map (about 2 km wide), in the standard "vector tile" format.
struct Tile: Hashable {
    static let zoom = 14
    let x: Int, y: Int
    var name: String { "\(Tile.zoom)-\(x)-\(y)" }

    // the squares within reach of where you are
    static func near(_ lat: Double, _ lon: Double, metres: Double) -> [Tile] {
        let n = Double(1 << zoom)
        let across = metres / (111_320 * cos(lat * .pi / 180)), down = metres / 111_320
        func col(_ l: Double) -> Int { Int((l + 180) / 360 * n) }
        func row(_ l: Double) -> Int { Int((1 - asinh(tan(l * .pi / 180)) / .pi) / 2 * n) }
        var out: [Tile] = []
        for x in col(lon - across)...col(lon + across) {
            for y in row(lat + down)...row(lat - down) { out.append(Tile(x: x, y: y)) }
        }
        return out
    }

    struct Reader {
        let d: [UInt8]
        var i: Int
        let end: Int
        init(_ d: [UInt8], _ r: Range<Int>) { self.d = d; i = r.lowerBound; end = r.upperBound }
        mutating func number() -> Int? {
            var v: UInt64 = 0, shift: UInt64 = 0
            while i < end && shift < 64 {
                let b = d[i]; i += 1
                v |= UInt64(b & 127) << shift
                if b < 128 { return Int(truncatingIfNeeded: v) }
                shift += 7
            }
            return nil
        }
        // next field: its number, plus either a value or a range of bytes
        mutating func next() -> (field: Int, value: Int, range: Range<Int>)? {
            guard i < end, let key = number() else { return nil }
            switch key & 7 {
            case 0:
                guard let v = number() else { return nil }
                return (key >> 3, v, 0..<0)
            case 2:
                guard let n = number(), n >= 0, n <= end - i else { return nil }
                i += n
                return (key >> 3, 0, (i - n)..<i)
            case 1: i += 8; return i <= end ? (key >> 3, 0, 0..<0) : nil
            case 5: i += 4; return i <= end ? (key >> 3, 0, 0..<0) : nil
            default: return nil
            }
        }
    }

    struct Dot: Hashable { let x: Int, y: Int }

    func read(_ data: Data) -> [Way] {
        let d = [UInt8](data)
        func text(_ r: Range<Int>) -> String { String(decoding: d[r], as: UTF8.self) }
        var lines: [Int: [[Dot]]] = [:]
        var size = 4096.0
        var tile = Reader(d, 0..<d.count)
        while let part = tile.next() {
            guard part.field == 3 else { continue }
            var layer = Reader(d, part.range), name = "", keys: [String] = [], values: [String] = [], shapes: [Range<Int>] = []
            while let f = layer.next() {
                switch f.field {
                case 1: name = text(f.range)
                case 2: shapes.append(f.range)
                case 3: keys.append(text(f.range))
                case 4:
                    var v = Reader(d, f.range), word = ""
                    while let x = v.next() { if x.field == 1 { word = text(x.range) } }
                    values.append(word)
                case 5: size = Double(max(f.value, 1))
                default: break
                }
            }
            guard name == "transportation" || name == "waterway" else { continue }
            for shape in shapes {
                var f = Reader(d, shape), type = 0, tags: [String: String] = [:], path = 0..<0
                while let x = f.next() {
                    if x.field == 3 { type = x.value }
                    if x.field == 4 { path = x.range }
                    if x.field == 2 {
                        var t = Reader(d, x.range)
                        while let k = t.number(), let v = t.number() {
                            if keys.indices.contains(k) && values.indices.contains(v) { tags[keys[k]] = values[v] }
                        }
                    }
                }
                guard type == 2, let kind = Tile.kind(name, tags["class"] ?? "", tags["subclass"] ?? "") else { continue }
                lines[kind, default: []] += Tile.lines(Reader(d, path))
            }
        }
        let n = Double(1 << Tile.zoom)
        return lines.flatMap { kind, all in
            Tile.join(all).map { line in
                Way(kind: kind, pts: line.map { p in
                    let across = (Double(x) + Double(p.x) / size) / n, down = (Double(y) + Double(p.y) / size) / n
                    return (atan(sinh(.pi * (1 - 2 * down))) * 180 / .pi, across * 360 - 180)
                })
            }
        }
    }

    static func kind(_ layer: String, _ type: String, _ sub: String) -> Int? {
        if layer == "waterway" { return type == "river" || type == "canal" ? 0 : nil }
        switch type {
        case "motorway", "trunk": return 3
        case "primary", "secondary", "tertiary": return 2
        case "minor", "busway": return 1
        case "path": return sub == "cycleway" || sub == "pedestrian" ? 1 : nil
        default: return nil
        }
    }

    static func lines(_ path: Reader) -> [[Dot]] {
        var r = path, out: [[Dot]] = [], x = 0, y = 0
        while let command = r.number() {
            guard command & 7 == 1 || command & 7 == 2 else { continue }
            for _ in 0..<min(command >> 3, 100_000) {
                guard let a = r.number(), let b = r.number() else { return out.filter { $0.count > 1 } }
                x += (a >> 1) ^ -(a & 1)
                y += (b >> 1) ^ -(b & 1)
                if command & 7 == 1 { out.append([]) }
                if out.isEmpty { return [] }
                out[out.count - 1].append(Dot(x: x, y: y))
            }
        }
        return out.filter { $0.count > 1 }
    }

    // Streets arrive chopped into small bits. Joining them makes them quicker to send.
    static func join(_ bits: [[Dot]]) -> [[Dot]] {
        var starts: [Dot: [Int]] = [:]
        for (i, b) in bits.enumerated() { starts[b[0], default: []].append(i) }
        let ends = Set(bits.map { $0[$0.count - 1] })
        var used = [Bool](repeating: false, count: bits.count), out: [[Dot]] = []
        let order = bits.indices.filter { !ends.contains(bits[$0][0]) } + Array(bits.indices)
        for i in order where !used[i] {
            used[i] = true
            var line = bits[i]
            while let next = starts[line[line.count - 1]]?.first(where: { !used[$0] }) {
                used[next] = true
                line += bits[next].dropFirst()
            }
            out.append(line)
        }
        return out
    }
}

enum StreetMap {
    static let maxPoints = 120          // same as MAXP in the Arduino sketch
    // A bigger area than the screen shows, so the screen can zoom by itself.
    static let you = (x: 240.0, y: 180.0)
    static let size = (x: 479.0, y: 254.0)
    static let scale = 0.45             // steps per metre
    static let reach = 670.0            // metres from you to the furthest corner

    // Everything turned so the way you are riding is up, like a game minimap.
    static func messages(_ ways: [Way], lat: Double, lon: Double, heading: Double) -> [String] {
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
                    let bonus: Double = way.kind == 1 ? 0 : 120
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
        var lines = ["Z\(Int(heading) % 360)"]       // which way this map faces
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
            if worst > 1.1 { keep.insert(at); jobs.append((i, at)); jobs.append((at, j)) }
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
    @Published var useCompass = true
    @Published var found: [CBPeripheral] = []
    @Published var status = "Not connected"
    @Published var connected = false
    @Published var gpsInfo = "GPS: waiting"
    @Published var mapInfo = "Map: waiting for GPS"
    @Published var lastNote = "None yet"
    @Published var sentInfo = "Sent to screen: nothing yet"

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

    private var tiles: [Tile: [Way]] = [:]
    private var loading = Set<Tile>()
    private var retryAt = Date.distantPast
    private var failing = false
    private var sent = 0
    private var here: CLLocation?
    private var heading = 0.0
    private var sentHeading = -99.0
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
        loc.headingFilter = 4
        loc.startUpdatingHeading()
        // .common keeps these going while you scroll or drag a slider
        RunLoop.main.add(Timer(timeInterval: 0.03, repeats: true) { [weak self] _ in self?.flush() }, forMode: .common)
        RunLoop.main.add(Timer(timeInterval: 1, repeats: true) { [weak self] _ in self?.heartbeat() }, forMode: .common)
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

    func resendMap() { drawn = nil; mapLines = []; retryAt = .distantPast }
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
                if mapLines.isEmpty { mapRest = Date().addingTimeInterval(0.6) }   // time to draw
            }
            else { return }
            out = Data((text + "\n").utf8)
            sent += 1
        }
        let piece = Data(out.prefix(20))
        out = Data(out.dropFirst(20))
        d.writeValue(piece, for: c, type: c.properties.contains(.writeWithoutResponse) ? .withoutResponse : .withResponse)
    }

    private func heartbeat() {
        send("O", clock.string(from: Date()))
        if connected { sentInfo = "Sent to screen: \(sent) messages" }
        guard let h = here else { send("G", "0"); return }
        let a = h.horizontalAccuracy
        send("G", a < 0 ? "0" : a < 10 ? "4" : a < 25 ? "3" : a < 60 ? "2" : "1")
        loadTiles(h)
        // wait for every square you can see, so the map never arrives in halves
        let view = Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: StreetMap.reach)
        let ready = view.allSatisfy { tiles[$0] != nil } || (failing && view.contains { tiles[$0] != nil })
        guard pipe != nil, mapLines.isEmpty, ready else { return }
        var turned = abs(heading - drawnHeading)
        if turned > 180 { turned = 360 - turned }
        if drawn == nil || h.distance(from: drawn!) > 8 || turned > 12 || Date().timeIntervalSince(drawnAt) > 30 { redraw(h) }
    }

    private func redraw(_ h: CLLocation) {
        drawn = h
        drawnAt = Date()
        drawnHeading = heading
        let ways = tiles.values.flatMap { $0 }
        mapLines = StreetMap.messages(ways, lat: h.coordinate.latitude, lon: h.coordinate.longitude,
                                      heading: heading)
        mapInfo = mapLines.isEmpty ? "Map: no streets near you" : "Map: sent \(clock.string(from: Date())), \(ways.count) streets loaded"
    }

    // Real streets: OpenStreetMap data from OpenFreeMap. Each square is kept on the phone, so it only downloads once.
    // It loads a bit further than you can see, so the next square is ready before you reach it.
    private func loadTiles(_ h: CLLocation) {
        let want = Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: 1200)
        if tiles.count > 12 { tiles = tiles.filter { want.contains($0.key) } }
        let folder = FileManager.default.urls(for: .cachesDirectory, in: .userDomainMask)[0]
        for tile in want where tiles[tile] == nil && !loading.contains(tile) && loading.count < 4 {
            let file = folder.appendingPathComponent("streets-\(tile.name).pbf")
            if let saved = try? Data(contentsOf: file) {
                loading.insert(tile)
                DispatchQueue.global().async { [weak self] in
                    let ways = tile.read(saved)
                    DispatchQueue.main.async { self?.use(tile, ways) }
                }
            } else if Date() >= retryAt {
                loading.insert(tile)
                download(tile, file)
            }
        }
    }

    private func download(_ tile: Tile, _ file: URL) {
        if tiles.isEmpty { mapInfo = "Map: downloading streets..." }
        var req = URLRequest(url: URL(string: "https://tiles.openfreemap.org/planet/latest/\(Tile.zoom)/\(tile.x)/\(tile.y).pbf")!)
        req.timeoutInterval = 20
        req.setValue("BikeDash/1.0 (github.com/botforgelabs)", forHTTPHeaderField: "User-Agent")
        URLSession.shared.dataTask(with: req) { [weak self] data, response, error in
            let code = (response as? HTTPURLResponse)?.statusCode ?? 0
            let good = code == 200 || code == 204
            let ways = good ? tile.read(data ?? Data()) : []
            if good, let data { try? data.write(to: file) }
            DispatchQueue.main.async {
                guard let self else { return }
                if good { self.use(tile, ways); return }
                self.loading.remove(tile)
                self.failing = true
                self.retryAt = Date().addingTimeInterval(10)
                self.mapInfo = "Map: download failed (\(error?.localizedDescription ?? "error \(code)")), trying again"
            }
        }.resume()
    }

    private func use(_ tile: Tile, _ ways: [Way]) {
        loading.remove(tile)
        tiles[tile] = ways
        if loading.isEmpty { failing = false }
        if let h = here, Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: StreetMap.reach).contains(tile) { drawn = nil }
        mapInfo = "Map: \(tiles.values.reduce(0) { $0 + $1.count }) streets loaded"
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
        if now.course >= 0 && now.speed > 1.5 { face(now.course) }
        if useGPS { send("S", String(Int((max(now.speed, 0) * 3.6).rounded()))) }
        if Date().timeIntervalSince(lastLookup) > 5 {
            lastLookup = Date()
            geo.reverseGeocodeLocation(now) { [weak self] places, _ in
                guard let self, let p = places?.first else { return }
                self.send("A", plain(p.thoroughfare ?? p.name ?? "Unknown road", 23))
            }
        }
    }

    // GPS knows which way you ride, but only while you move. When you are slow or stopped the compass takes over.
    func locationManager(_ m: CLLocationManager, didUpdateHeading h: CLHeading) {
        guard useCompass, h.headingAccuracy >= 0, (here?.speed ?? 0) <= 1.5 else { return }
        face(h.trueHeading >= 0 ? h.trueHeading : h.magneticHeading)
    }

    private func face(_ degrees: Double) {
        heading = degrees
        if abs(degrees - sentHeading) >= 3 { sentHeading = degrees; send("D", String(Int(degrees) % 360)) }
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
        sentHeading = -99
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
                    if bike.connected { Text(bike.sentInfo) }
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
                    if !estimate { slider("Test watts", $watts, 0...5000, 50, "W") }
                    slider("Battery %", $battery, 0...100, 1, "B")
                    picker("Mode", $mode, [(1, "1"), (2, "2"), (3, "3"), (4, "4"), (5, "5")], "M")
                    picker("Units", $units, [(0, "km/h"), (1, "mph")], "U")
                }
                Section("Map") {
                    Text(bike.gpsInfo)
                    Toggle("Compass when stopped", isOn: $bike.useCompass)
                    Text(bike.mapInfo)
                    Button("Resend map") { bike.resendMap() }
                    Text("OpenFreeMap © OpenMapTiles Data from OpenStreetMap").font(.caption)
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
