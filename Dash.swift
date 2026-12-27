import SwiftUI
import CoreBluetooth
import CoreLocation
import CoreMotion
import CallKit
import Network

// MARK: - Streets, cut down to what the bike screen can hold

struct Way {
    let kind: Int                       // 0 water, 1 small street, 2 main road, 3 highway
    let pts: [(Double, Double)]         // latitude, longitude
}

// A street with its name
struct Road {
    let name: String
    let pts: [(Double, Double)]         // latitude, longitude

    // The street you are on. It keeps the name it has unless another one is clearly closer, so it doesn't flicker.
    static func nearest(_ roads: [Road], _ lat: Double, _ lon: Double, way: Double?, now: String) -> String? {
        let down = 111_320.0, across = 111_320 * cos(lat * .pi / 180)
        var best = 35.0, pick: String?
        for road in roads {
            var last: (Double, Double)?
            for p in road.pts {
                let b = ((p.1 - lon) * across, (p.0 - lat) * down)            // metres east and north of you
                defer { last = b }
                guard let a = last else { continue }
                let dx = b.0 - a.0, dy = b.1 - a.1
                let long = dx * dx + dy * dy
                if long == 0 { continue }
                let t = min(1, max(0, -(a.0 * dx + a.1 * dy) / long))
                var off = hypot(a.0 + t * dx, a.1 + t * dy)
                if off > 35 { continue }
                if let way {                                                  // a side street you cross doesn't count
                    let turn = way * .pi / 180
                    off += 15 * (1 - abs(dx * sin(turn) + dy * cos(turn)) / long.squareRoot())
                }
                if road.name == now { off -= 6 }
                if off < best { best = off; pick = road.name }
            }
        }
        return pick
    }
}

// Everything the app needs from one square of the map
struct Area {
    var ways: [Way] = []
    var roads: [Road] = []
    var good = false                    // false = the file is damaged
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

    // the square a place is in
    static func at(_ lat: Double, _ lon: Double) -> Tile { near(lat, lon, metres: 0)[0] }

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

    func read(_ data: Data) -> Area {
        let d = [UInt8](data)
        func text(_ r: Range<Int>) -> String { String(decoding: d[r], as: UTF8.self) }
        var lines: [Int: [[Dot]]] = [:]
        var size = 4096.0
        let n = Double(1 << Tile.zoom)
        func place(_ p: Dot) -> (Double, Double) {
            let across = (Double(x) + Double(p.x) / size) / n, down = (Double(y) + Double(p.y) / size) / n
            return (atan(sinh(.pi * (1 - 2 * down))) * 180 / .pi, across * 360 - 180)
        }
        var area = Area()
        var layers = 0
        var tile = Reader(d, 0..<d.count)
        while let part = tile.next() {
            guard part.field == 3 else { continue }
            layers += 1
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
            let named = name == "transportation_name"
            guard named || name == "transportation" || name == "waterway" else { continue }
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
                if named {
                    // paths beside a road have names too, but you aren't riding on those
                    let onFoot = tags["class"] == "path" && tags["subclass"] != "cycleway"
                    let word = tags["name:latin"] ?? tags["name"] ?? ""
                    if type == 2 && !onFoot && !word.isEmpty {
                        for line in Tile.lines(Reader(d, path)) { area.roads.append(Road(name: word, pts: line.map(place))) }
                    }
                    continue
                }
                guard type == 2, let kind = Tile.kind(name, tags["class"] ?? "", tags["subclass"] ?? "") else { continue }
                lines[kind, default: []] += Tile.lines(Reader(d, path))
            }
        }
        for (kind, all) in lines {
            for line in Tile.join(all) { area.ways.append(Way(kind: kind, pts: line.map(place))) }
        }
        area.good = d.isEmpty || (layers > 0 && tile.i >= tile.end)
        return area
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

// A flat grid laid over the area you ride in, so a street always lands on the same grid step.
struct Grid {
    static let scale = 0.34             // steps per metre
    let lat: Double, lon: Double, perLon: Double

    init(_ c: CLLocationCoordinate2D) {
        lat = c.latitude
        lon = c.longitude
        perLon = 111_320 * cos(c.latitude * .pi / 180)
    }
    // steps east and south of the start of the grid
    func at(_ la: Double, _ lo: Double) -> (Double, Double) {
        return ((lo - lon) * perLon * Grid.scale, (lat - la) * 111_320 * Grid.scale)
    }
}

// Picks the streets around you and packs them for the screen. North is up: the Mega turns the map by itself.
enum StreetMap {
    static let maxPoints = 200          // same as MAXP in the Arduino sketch
    static let radius = 250.0           // steps from the middle to the furthest street
    static let reach = 740.0            // the same in metres
    static let near = 75.0              // steps you can see at the closest zoom, whichever way you turn

    struct Line {
        let kind: Int
        var pts: [(Double, Double)]
    }
    struct Choice {
        let line: Line
        let dots: [(Double, Double)]    // the line again, with a dot at least every 6 steps
        let tier: Int                   // 0 near you, 1 in view when zoomed out, 2 the rest
        let score: Double
    }

    static func messages(_ ways: [Way], _ grid: Grid, _ middle: Tile.Dot, heading: Double) -> [String] {
        let turn = heading * .pi / 180
        let co = cos(turn), si = sin(turn)
        var all: [Choice] = []
        for line in chain(cutOut(ways, grid, middle)) {
            let dots = dotted(line.pts)
            var closest = 1e9, seen = 0.0
            for p in dots {
                closest = min(closest, hypot(p.0, p.1))
                let x = p.0 * co + p.1 * si
                let y = p.1 * co - p.0 * si
                if abs(x) <= 180 && y >= -135 && y <= 57 { seen += 6 }     // on the screen at the furthest zoom
            }
            let bonus: Double = line.kind == 1 ? 0 : line.kind == 3 ? 120 : 60
            let tier = closest < near ? 0 : seen > 0 ? 1 : 2
            all.append(Choice(line: line, dots: dots, tier: tier, score: closest - bonus - min(seen, 150) * 0.6))
        }
        all.sort { a, b in a.tier != b.tier ? a.tier < b.tier : a.score < b.score }

        // Try to fit everything. If it doesn't fit, draw far-away bends more roughly and try again.
        var codes: [String] = []
        for slack in [1.0, 1.5, 2.0, 2.6] {
            let (found, missed) = fit(all, slack)
            codes = found
            if missed == 0 { break }
        }
        var out: [String] = []
        for i in stride(from: 0, to: codes.count, by: 10) {
            let number = String(decoding: [UInt8(48 + i / 10)], as: UTF8.self)     // so a lost line can be noticed
            out.append("Q" + number + codes[i..<min(i + 10, codes.count)].joined())
        }
        return out + ["Y"]
    }

    static func fit(_ all: [Choice], _ slack: Double) -> (codes: [String], missed: Int) {
        var drawn = Set<Tile.Dot>(), codes: [String] = [], missed = 0
        func cell(_ p: (Double, Double)) -> Tile.Dot {
            return Tile.Dot(x: Int((p.0 / 4).rounded()), y: Int((p.1 / 4).rounded()))
        }
        for c in all {
            // skip a street that would be drawn on top of another one, like the other side of a wide road
            var fresh = 0
            for p in c.dots {
                let q = cell(p)
                var hit = false
                for dx in -1...1 {
                    for dy in -1...1 where drawn.contains(Tile.Dot(x: q.x + dx, y: q.y + dy)) { hit = true }
                }
                if !hit { fresh += 1 }
            }
            if fresh * 4 <= c.dots.count || (fresh < 3 && c.tier > 0) { continue }
            guard let pts = tidy(c.line.pts, slack) else { continue }
            if codes.count + pts.count > maxPoints {
                if c.tier < 2 { missed += 1 }
                continue
            }
            for (i, p) in pts.enumerated() { codes.append(code(p.0 + 256, p.1 + 256, c.line.kind, i == 0)) }
            for p in c.dots { drawn.insert(cell(p)) }
        }
        return (codes, missed)
    }

    // the parts of the streets inside the circle, counted from the middle
    static func cutOut(_ ways: [Way], _ grid: Grid, _ middle: Tile.Dot) -> [Line] {
        var out: [Line] = []
        for way in ways {
            let xy: [(Double, Double)] = way.pts.map { p in
                let g = grid.at(p.0, p.1)
                return (g.0 - Double(middle.x), g.1 - Double(middle.y))
            }
            var run: [(Double, Double)] = []
            func finish() {
                if run.count > 1 { out.append(Line(kind: way.kind, pts: run)) }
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
        return out
    }

    // the part of a line that is inside the circle, and whether it runs out of it
    static func clip(_ a: (Double, Double), _ b: (Double, Double)) -> ((Double, Double), (Double, Double), leaves: Bool)? {
        let dx = b.0 - a.0, dy = b.1 - a.1
        let long = dx * dx + dy * dy
        if long == 0 { return nil }
        let along = a.0 * dx + a.1 * dy
        let from = a.0 * a.0 + a.1 * a.1 - radius * radius
        let d = along * along - long * from
        if d <= 0 { return nil }
        let root = d.squareRoot()
        let t0 = max(0, (-along - root) / long), t1 = min(1, (-along + root) / long)
        if t0 >= t1 { return nil }
        return ((a.0 + t0 * dx, a.1 + t0 * dy), (a.0 + t1 * dx, a.1 + t1 * dy), leaves: t1 < 1)
    }

    // Join streets that meet and carry on in much the same direction. Fewer, longer lines need fewer points.
    static func chain(_ lines: [Line]) -> [Line] {
        func key(_ p: (Double, Double)) -> Tile.Dot {
            return Tile.Dot(x: Int((p.0 * 4).rounded()), y: Int((p.1 * 4).rounded()))
        }
        func direction(_ a: (Double, Double), _ b: (Double, Double)) -> (Double, Double) {
            let long = max(hypot(b.0 - a.0, b.1 - a.1), 0.000001)
            return ((b.0 - a.0) / long, (b.1 - a.1) / long)
        }
        var ends: [Tile.Dot: [Int]] = [:]
        for (i, l) in lines.enumerated() {
            ends[key(l.pts[0]), default: []].append(i)
            ends[key(l.pts[l.pts.count - 1]), default: []].append(i)
        }
        var used = [Bool](repeating: false, count: lines.count)

        func grow(_ start: [(Double, Double)], _ kind: Int) -> [(Double, Double)] {
            var line = start
            while true {
                let end = line[line.count - 1]
                let d = direction(line[line.count - 2], end)
                var best = 0.5, pick = -1
                var more: [(Double, Double)] = []
                for j in ends[key(end)] ?? [] where !used[j] && lines[j].kind == kind {
                    let other = lines[j].pts
                    let next = key(other[0]) == key(end) ? other : Array(other.reversed())
                    let g = direction(next[0], next[1])
                    let same = d.0 * g.0 + d.1 * g.1
                    if same > best { best = same; pick = j; more = next }
                }
                if pick < 0 { return line }
                used[pick] = true
                line += more.dropFirst()
            }
        }

        var out: [Line] = []
        for i in lines.indices where !used[i] {
            used[i] = true
            let forward = grow(lines[i].pts, lines[i].kind)
            out.append(Line(kind: lines[i].kind, pts: grow(Array(forward.reversed()), lines[i].kind)))
        }
        return out
    }

    static func dotted(_ pts: [(Double, Double)]) -> [(Double, Double)] {
        var out: [(Double, Double)] = []
        for (a, b) in zip(pts, pts.dropFirst()) {
            let n = max(1, Int((hypot(b.0 - a.0, b.1 - a.1) / 6).rounded(.up)))
            for j in 0...n {
                let t = Double(j) / Double(n)
                out.append((a.0 + (b.0 - a.0) * t, a.1 + (b.1 - a.1) * t))
            }
        }
        return out
    }

    // drop points that don't change the shape. Far away, a bit more change is allowed (slack).
    static func tidy(_ run: [(Double, Double)], _ slack: Double) -> [(Int, Int)]? {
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
                var off = hypot(p.0 - a.0, p.1 - a.1)
                if long >= 0.5 {
                    let area = (b.0 - a.0) * (a.1 - p.1) - (a.0 - p.0) * (b.1 - a.1)
                    off = abs(area) / long
                }
                let away = max(0, hypot(p.0, p.1) - near)
                off /= min(slack, 1 + away / 40 * (slack - 1))
                if off > worst { worst = off; at = k }
            }
            if worst > 1 { keep.insert(at); jobs.append((i, at)); jobs.append((at, j)) }
        }
        var out: [(Int, Int)] = []
        for k in keep.sorted() {
            let p = (Int(run[k].0.rounded()), Int(run[k].1.rounded()))
            if let last = out.last, last == p { continue }
            out.append(p)
        }
        return out.count > 1 ? out : nil
    }

    // one point = 4 letters, with a small check so the Arduino can skip damaged ones. x and y are 0 to 511.
    static func code(_ x: Int, _ y: Int, _ kind: Int, _ start: Bool) -> String {
        let a = x & 63
        let b = (x >> 6) & 7 | (y & 7) << 3
        let c = (y >> 3) & 63
        let d = kind | (start ? 4 : 0)
        let check = (a + b * 3 + c * 5 + d * 7) & 7
        let four: [Int] = [a, b, c, d | check << 3]
        return String(decoding: four.map { UInt8($0 + 48) }, as: UTF8.self)
    }
}

// MARK: - Lets the iPhone's Shortcuts app hand messages to this app

final class Inbox {
    enum Result { case wait, bad, note(String, String) }
    private var listener: NWListener?
    private let got: (String, String) -> Void

    private let ready: (Bool) -> Void

    init(ready: @escaping (Bool) -> Void, got: @escaping (String, String) -> Void) {
        self.ready = ready
        self.got = got
        start()
    }

    func start() {
        listener?.cancel()
        let how = NWParameters.tcp
        how.requiredInterfaceType = .loopback          // only this phone can reach it
        how.allowLocalEndpointReuse = true
        listener = try? NWListener(using: how, on: 8765)
        let mine = listener
        listener?.stateUpdateHandler = { [weak self] state in
            guard let self, self.listener === mine else { return }
            switch state {
            case .ready: self.ready(true)
            case .failed:                              // iOS stops it now and then, so start again
                self.ready(false)
                DispatchQueue.main.asyncAfter(deadline: .now() + 2) { if self.listener === mine { self.start() } }
            default: break
            }
        }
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

// MARK: - Settings that are kept when the app closes

enum Store {
    static let d = UserDefaults.standard
    static func bool(_ key: String, _ normal: Bool) -> Bool { d.object(forKey: key) as? Bool ?? normal }
    static func number(_ key: String, _ normal: Double) -> Double { d.object(forKey: key) as? Double ?? normal }
    static func int(_ key: String, _ normal: Int) -> Int { d.object(forKey: key) as? Int ?? normal }
}

struct Message: Identifiable {
    let id = UUID()
    let from: String
    let text: String
    let time = Date()
}

struct Found: Identifiable {
    let id: UUID
    let device: CBPeripheral
    let name: String
    let likely: Bool                    // it says it has the service our screen uses
}

enum LinkState { case off, blocked, idle, searching, connecting, reconnecting, connected }

// MARK: - Bluetooth, GPS and calls

final class Bike: NSObject, ObservableObject, CBCentralManagerDelegate, CBPeripheralDelegate, CLLocationManagerDelegate, CXCallObserverDelegate {
    // what the app shows
    @Published var link = LinkState.idle
    @Published var problem = ""
    @Published var found: [Found] = []
    @Published var screenName = Store.d.string(forKey: "screenName") ?? ""
    @Published var speed = 0.0                      // km/h
    @Published var street = ""
    @Published var bars = 0
    @Published var accuracy = -1.0                  // metres, below 0 = unknown
    @Published var gpsBlocked = false
    @Published var mapInfo = "Waiting for GPS"
    @Published var mapGood = false
    @Published var alerts: [Message] = []
    @Published var alertsReady = false
    @Published var sent = 0
    @Published var distance = Store.number("distance", 0)         // metres
    @Published var topSpeed = Store.number("topSpeed", 0)         // km/h
    @Published var rideTime = Store.number("rideTime", 0)         // seconds in motion

    // settings, kept
    @Published var useGPS = Store.bool("useGPS", true) {
        didSet { Store.d.set(useGPS, forKey: "useGPS"); if !useGPS { sendTestSpeed() } }
    }
    @Published var useCompass = Store.bool("useCompass", true) { didSet { Store.d.set(useCompass, forKey: "useCompass") } }
    @Published var callAlerts = Store.bool("callAlerts", true) { didSet { Store.d.set(callAlerts, forKey: "callAlerts") } }
    @Published var textAlerts = Store.bool("textAlerts", true) { didSet { Store.d.set(textAlerts, forKey: "textAlerts") } }
    @Published var keepAwake = Store.bool("keepAwake", true) { didSet { Store.d.set(keepAwake, forKey: "keepAwake") } }
    @Published var battery = Store.number("battery", 80) { didSet { Store.d.set(battery, forKey: "battery"); send("B", String(Int(battery))) } }
    @Published var estimate = Store.bool("estimate", true) { didSet { Store.d.set(estimate, forKey: "estimate"); sendWatts() } }
    @Published var testWatts = Store.number("testWatts", 0) { didSet { Store.d.set(testWatts, forKey: "testWatts"); sendWatts() } }
    @Published var testSpeed = 0.0 { didSet { sendTestSpeed() } }
    // These two can also be changed on the bike screen, so they are only sent when you change them here.
    @Published var mode = Store.int("mode", 1) { didSet { Store.d.set(mode, forKey: "mode"); send("M", String(mode)) } }
    @Published var mph = Store.bool("mph", false) { didSet { Store.d.set(mph, forKey: "mph"); send("U", mph ? "1" : "0") } }

    private let loc = CLLocationManager()
    private let motion = CMMotionManager()
    private var motionAt = 0.0
    private var compass: Double?                    // what the compass says
    private var course: Double?                     // the way you ride, says GPS
    private var courseAt = Date.distantPast
    private let geo = CLGeocoder()
    private let calls = CXCallObserver()
    private var rang = Set<UUID>()
    private var inbox: Inbox?
    private var central: CBCentralManager?
    private var device: CBPeripheral?
    private var pipe: CBCharacteristic?
    private var waiting = false                     // for the answer to the last piece, on modules that give one
    private var attempt = 0
    private var started = false

    private var queue: [String: String] = [:]                      // newest value wins
    private var notes: [String] = []
    private var mapLines: [String] = []
    private var out = Data()
    private var mapTurn = false                     // map lines and other messages take turns

    private var tiles: [Tile: Area] = [:]
    private var loading = Set<Tile>()
    private var refreshed = Set<Tile>()
    private var retryAt = Date.distantPast
    private var failing = false
    private var here: CLLocation?
    private var hereAt = Date.distantPast
    private var savedAt = Date.distantPast
    private var heading = 0.0
    private var sentFacing = ""
    private var grid: Grid?
    private var middle = Tile.Dot(x: 0, y: 0)       // the grid step in the middle of the map on the screen
    private var fresh = true                        // the screen has no map yet, or an unknown one
    private var stale = true                        // streets have changed since the last map
    private var building = false
    private var first: [String] = []                // goes out before everything else
    private var sentPlace = (x: 9999, y: 9999)
    private var sentPlaceAt = Date.distantPast
    private var drawnHeading = 0.0
    private var drawnAt = Date.distantPast
    private var lastLookup = Date.distantPast
    private let clock = DateFormatter()

    // Called after the welcome pages, because this makes iOS ask for permission.
    func start() {
        if started { return }
        started = true
        clock.locale = Locale(identifier: "en_US_POSIX")
        clock.dateFormat = "HH:mm"
        central = CBCentralManager(delegate: self, queue: .main)
        calls.setDelegate(self, queue: .main)
        inbox = Inbox(ready: { [weak self] ok in self?.alertsReady = ok }) { [weak self] from, text in
            guard let self, self.textAlerts else { return }
            self.note(from, text)
        }
        loc.delegate = self
        loc.desiredAccuracy = kCLLocationAccuracyBest
        loc.activityType = .otherNavigation
        loc.pausesLocationUpdatesAutomatically = false
        let modes = Bundle.main.object(forInfoDictionaryKey: "UIBackgroundModes") as? [String] ?? []
        if modes.contains("location") { loc.allowsBackgroundLocationUpdates = true }   // keeps going with the phone locked
        loc.requestWhenInUseAuthorization()
        loc.startUpdatingLocation()
        loc.headingFilter = 1
        loc.startUpdatingHeading()
        // The gyroscope feels a turn at once. GPS only knows it a second later.
        if motion.isDeviceMotionAvailable {
            motion.deviceMotionUpdateInterval = 0.08
            motion.startDeviceMotionUpdates(to: .main) { [weak self] m, _ in
                if let m { self?.feel(m) }
            }
        }
        // .common keeps these going while you scroll or drag a slider
        RunLoop.main.add(Timer(timeInterval: 0.03, repeats: true) { [weak self] _ in self?.flush() }, forMode: .common)
        RunLoop.main.add(Timer(timeInterval: 1, repeats: true) { [weak self] _ in self?.heartbeat() }, forMode: .common)
        RunLoop.main.add(Timer(timeInterval: 0.25, repeats: true) { [weak self] _ in self?.place() }, forMode: .common)
    }

    // ---------- sending ----------

    private func send(_ key: String, _ value: String) { queue[key] = value }
    private func sendWatts() { send("W", estimate ? "-1" : String(Int(testWatts))) }
    private func sendTestSpeed() {
        if useGPS { return }
        speed = testSpeed
        send("S", String(Int(testSpeed)))
    }

    func note(_ from: String, _ text: String) {
        let who = plain(from, 16), what = plain(text, 39)
        notes.append("N" + (who.isEmpty ? "Message" : who) + "|" + (what.isEmpty ? "(no text)" : what))
        if notes.count > 3 { notes.removeFirst() }
        alerts.insert(Message(from: from.isEmpty ? "Message" : from, text: text), at: 0)
        if alerts.count > 20 { alerts.removeLast() }
    }

    func resendMap() {
        fresh = true
        first = []
        mapLines = []
        queue["L"] = nil
        retryAt = .distantPast
    }

    func wake() { if started { inbox?.start() } }

    func resetTrip() {
        distance = 0
        topSpeed = 0
        rideTime = 0
        saveTrip()
    }
    private func saveTrip() {
        savedAt = Date()
        Store.d.set(distance, forKey: "distance")
        Store.d.set(topSpeed, forKey: "topSpeed")
        Store.d.set(rideTime, forKey: "rideTime")
    }

    // The module only manages 960 letters a second, so send small steady pieces.
    private func flush() {
        guard let d = device, let c = pipe else { return }
        // iOS throws a piece away without a word if it isn't ready for it. So ask first.
        let quick = c.properties.contains(.writeWithoutResponse)
        let busy = quick ? !d.canSendWriteWithoutResponse : waiting
        if busy { return }
        if out.isEmpty {
            let text: String
            if !first.isEmpty { text = first.removeFirst() }
            else if !notes.isEmpty { text = notes.removeFirst() }
            else if !mapLines.isEmpty && (mapTurn || queue.isEmpty) { text = mapLines.removeFirst(); mapTurn = false }
            else if let item = queue.first { queue[item.key] = nil; text = item.key + item.value; mapTurn = true }
            else { return }
            out = Data((text + "\n").utf8)
            sent += 1
        }
        let piece = Data(out.prefix(20))
        out = Data(out.dropFirst(20))
        waiting = !quick
        d.writeValue(piece, for: c, type: quick ? .withoutResponse : .withResponse)
    }
    func peripheral(_ p: CBPeripheral, didWriteValueFor c: CBCharacteristic, error: Error?) { waiting = false }

    private func heartbeat() {
        send("O", clock.string(from: Date()))
        if Date().timeIntervalSince(savedAt) > 15 { saveTrip() }
        let lost = Date().timeIntervalSince(hereAt) > 5             // in a tunnel, for example
        if lost {
            bars = 0
            accuracy = -1
            if useGPS { speed = 0; send("S", "0") }                 // never leave an old speed on the screen
        }
        send("G", String(bars))
        guard let h = here else { return }
        loadTiles(h)
        if !lost { nameStreet(h) }
        // wait for every square you can see, so the map never arrives in halves
        let view = Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: StreetMap.reach)
        let ready = view.allSatisfy { tiles[$0] != nil } || (failing && view.contains { tiles[$0] != nil })
        guard pipe != nil else { return }
        send("D", facing)                              // again, in case one got lost
        guard mapLines.isEmpty, first.isEmpty, !building, ready else { return }
        var turned = abs(heading - drawnHeading)
        if turned > 180 { turned = 360 - turned }
        let now = spot(h)
        let moved = hypot(Double(now.x - middle.x), Double(now.y - middle.y))
        if fresh || stale || moved > 25 || turned > 45 || Date().timeIntervalSince(drawnAt) > 60 { redraw(h) }
    }

    // ---------- the map ----------

    private var facing: String { String(((Int(heading.rounded()) % 360) + 360) % 360) }

    // the grid step you are on
    private func spot(_ h: CLLocation) -> Tile.Dot {
        guard let g = grid else { return middle }
        let p = g.at(h.coordinate.latitude, h.coordinate.longitude)
        return Tile.Dot(x: Int(p.0.rounded()), y: Int(p.1.rounded()))
    }

    // Tells the screen where you are, in quarter steps, so it can slide the map by itself. GPS comes once a second.
    // In between, this works out where you must be by now from your speed and direction.
    private func place() {
        guard pipe != nil, !fresh, let g = grid, let h = here else { return }
        var p = g.at(h.coordinate.latitude, h.coordinate.longitude)
        let riding = h.speed > 1
        if riding {
            let late = min(max(Date().timeIntervalSince(h.timestamp), 0), 1.5)
            let gone = h.speed * late * Grid.scale
            p.0 += gone * sin(heading * .pi / 180)
            p.1 -= gone * cos(heading * .pi / 180)
        }
        let x = Int(((p.0 - Double(middle.x)) * 4).rounded()), y = Int(((p.1 - Double(middle.y)) * 4).rounded())
        if abs(x) > 1000 || abs(y) > 1000 { return }
        let moved = max(abs(x - sentPlace.x), abs(y - sentPlace.y))
        // GPS wanders a little when you stand still, so ignore small moves then
        if moved >= (riding ? 1 : 8) || Date().timeIntervalSince(sentPlaceAt) > 5 {
            sentPlace = (x, y)
            sentPlaceAt = Date()
            send("L", "\(x),\(y)")
        }
    }

    private func redraw(_ h: CLLocation) {
        building = true
        stale = false
        drawnAt = Date()
        drawnHeading = heading
        // a new grid after about 20 km, because the earth is not flat
        if let g = grid {
            let p = g.at(h.coordinate.latitude, h.coordinate.longitude)
            if hypot(p.0, p.1) > 7000 { grid = nil; fresh = true }
        }
        let g = grid ?? Grid(h.coordinate)
        grid = g
        let next = spot(h), facingNow = heading
        let ways = tiles.values.flatMap { $0.ways }
        DispatchQueue.global(qos: .userInitiated).async { [weak self] in
            let lines = StreetMap.messages(ways, g, next, heading: facingNow)
            DispatchQueue.main.async { self?.deliver(lines, next) }
        }
    }

    private func deliver(_ lines: [String], _ next: Tile.Dot) {
        building = false
        guard pipe != nil else { return }
        let dx = next.x - middle.x, dy = next.y - middle.y
        if abs(dx) > 250 || abs(dy) > 250 { fresh = true }
        // Z alone empties the screen's map. With numbers it says how far the grid moved, and the old streets stay.
        first = [fresh ? "Z" : "Z\(dx),\(dy)"]
        fresh = false
        middle = next
        queue["L"] = nil
        sentPlace = (9999, 9999)
        mapLines = lines
        place()
        mapGood = lines.count > 1
        mapInfo = mapGood ? "Up to date" : "No streets near you"
    }

    // Real streets: OpenStreetMap data from OpenFreeMap. Each square is kept on the phone, so it works without signal.
    // It loads a bit further than you can see, so the next square is ready before you reach it.
    private func loadTiles(_ h: CLLocation) {
        let want = Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: 1200)
        if tiles.count > 12 { tiles = tiles.filter { want.contains($0.key) } }
        let folder = FileManager.default.urls(for: .cachesDirectory, in: .userDomainMask)[0]
        for tile in want where tiles[tile] == nil && !loading.contains(tile) && loading.count < 4 {
            let file = folder.appendingPathComponent("streets-\(tile.name).pbf")
            if let saved = try? Data(contentsOf: file) {
                loading.insert(tile)
                let facts = try? FileManager.default.attributesOfItem(atPath: file.path)
                let age = Date().timeIntervalSince(facts?[.modificationDate] as? Date ?? .distantPast)
                DispatchQueue.global().async { [weak self] in
                    let area = tile.read(saved)
                    if !area.good { try? FileManager.default.removeItem(at: file) }       // damaged, so get it again
                    DispatchQueue.main.async {
                        guard let self else { return }
                        self.loading.remove(tile)
                        guard area.good else { return }
                        self.use(tile, area)
                        // older than a month: use it now, and quietly get a new one
                        if age > 30 * 86_400 && !self.refreshed.contains(tile) {
                            self.refreshed.insert(tile)
                            self.download(tile, file, quiet: true)
                        }
                    }
                }
            } else if Date() >= retryAt {
                loading.insert(tile)
                download(tile, file, quiet: false)
            }
        }
    }

    private func download(_ tile: Tile, _ file: URL, quiet: Bool) {
        if tiles.isEmpty { mapInfo = "Downloading streets" }
        guard let url = URL(string: "https://tiles.openfreemap.org/planet/latest/\(Tile.zoom)/\(tile.x)/\(tile.y).pbf") else { return }
        var req = URLRequest(url: url)
        req.timeoutInterval = 20
        req.setValue("BikeDash/1.0 (github.com/botforgelabs)", forHTTPHeaderField: "User-Agent")
        URLSession.shared.dataTask(with: req) { [weak self] data, response, error in
            let code = (response as? HTTPURLResponse)?.statusCode ?? 0
            let bytes = data ?? Data()
            let area = tile.read(bytes)
            let good = (code == 200 || code == 204) && area.good     // a hotel's sign-in page is not a map
            if good { try? bytes.write(to: file, options: .atomic) }
            DispatchQueue.main.async {
                guard let self else { return }
                if !quiet { self.loading.remove(tile) }
                if good { self.use(tile, area); return }
                if quiet { return }
                self.failing = true
                self.retryAt = Date().addingTimeInterval(10)
                self.mapInfo = "No internet for new streets, trying again"
                self.mapGood = false
            }
        }.resume()
    }

    private func use(_ tile: Tile, _ area: Area) {
        tiles[tile] = area
        if loading.isEmpty { failing = false }
        if let h = here, Tile.near(h.coordinate.latitude, h.coordinate.longitude, metres: StreetMap.reach).contains(tile) { stale = true }
        if pipe == nil {
            mapGood = true
            mapInfo = "Streets are ready"
        }
    }

    // The name of the street you are on, from the same map data. Apple is only asked if the map doesn't know.
    private func nameStreet(_ h: CLLocation) {
        let lat = h.coordinate.latitude, lon = h.coordinate.longitude
        guard h.horizontalAccuracy < 60, let area = tiles[Tile.at(lat, lon)] else { return }
        let way: Double? = h.speed > 2 ? heading : nil
        if let name = Road.nearest(area.roads, lat, lon, way: way, now: street) {
            show(street: name)
        } else if Date().timeIntervalSince(lastLookup) > 30 {
            lastLookup = Date()
            geo.reverseGeocodeLocation(h) { [weak self] places, _ in
                guard let self, let p = places?.first else { return }
                self.show(street: p.thoroughfare ?? p.name ?? "Unnamed road")
            }
        }
    }
    private func show(street name: String) {
        if name != street { street = name }
        send("A", plain(name, 23))
    }

    // ---------- GPS, compass and gyroscope ----------

    func locationManagerDidChangeAuthorization(_ m: CLLocationManager) {
        gpsBlocked = m.authorizationStatus == .denied || m.authorizationStatus == .restricted
        if m.authorizationStatus == .authorizedWhenInUse || m.authorizationStatus == .authorizedAlways { m.startUpdatingLocation() }
    }
    func locationManager(_ m: CLLocationManager, didFailWithError error: Error) { }

    func locationManager(_ m: CLLocationManager, didUpdateLocations all: [CLLocation]) {
        // iOS starts with an old place it remembers. Don't use that.
        guard let now = all.last, now.horizontalAccuracy >= 0, Date().timeIntervalSince(now.timestamp) < 10 else { return }
        let before = here
        here = now
        hereAt = Date()
        accuracy = now.horizontalAccuracy
        bars = accuracy < 10 ? 4 : accuracy < 25 ? 3 : accuracy < 60 ? 2 : 1
        let going = now.speed > 0.5 ? now.speed : 0                 // GPS trembles a little when you stand still
        if now.course >= 0 && now.speed > 1.5 {
            course = now.course
            courseAt = Date()
            if !motion.isDeviceMotionActive { face(now.course) }
        }
        place()
        guard useGPS else { return }
        speed = going * 3.6
        send("S", String(Int(speed.rounded())))
        if let before, going > 0, accuracy < 50 {
            let time = now.timestamp.timeIntervalSince(before.timestamp)
            if time > 0 && time < 5 {
                distance += going * time
                rideTime += time
                topSpeed = max(topSpeed, speed)
            }
        }
    }

    // GPS knows which way you ride, but only while you move. When you are slow or stopped the compass takes over.
    func locationManager(_ m: CLLocationManager, didUpdateHeading h: CLHeading) {
        guard h.headingAccuracy >= 0 else { return }
        let way = h.trueHeading >= 0 ? h.trueHeading : h.magneticHeading
        compass = way
        if !motion.isDeviceMotionActive && useCompass && (here?.speed ?? 0) <= 1.5 { face(way) }
    }

    // About 12 times a second: the gyroscope says how fast you turn, and GPS or the compass slowly corrects it.
    private func feel(_ m: CMDeviceMotion) {
        let dt = min(max(m.timestamp - motionAt, 0), 0.5)
        motionAt = m.timestamp
        let riding = (here?.speed ?? 0) > 1.5
        guard riding || useCompass else { return }
        // Turning around the line that points down, so it doesn't matter how the phone is held. Right is positive.
        let g = m.gravity, r = m.rotationRate
        let turning = (r.x * g.x + r.y * g.y + r.z * g.z) * 180 / .pi           // degrees a second
        var now = heading
        if abs(turning) > 1 { now += turning * dt }
        var truth: Double?
        var pull = 0.0
        if riding {
            // GPS is late, so don't trust it in the middle of a turn
            if Date().timeIntervalSince(courseAt) < 1.5 && abs(turning) < 12 { truth = course; pull = 1.2 }
        } else {
            truth = compass
            pull = 2.5
        }
        if let truth {
            var off = (truth - now).truncatingRemainder(dividingBy: 360)
            if off > 180 { off -= 360 }
            if off < -180 { off += 360 }
            now += abs(off) > 60 ? off : off * min(1, pull * dt)
        }
        face(now)
    }

    private func face(_ degrees: Double) {
        heading = degrees.truncatingRemainder(dividingBy: 360)
        if heading < 0 { heading += 360 }
        if facing != sentFacing { sentFacing = facing; send("D", facing) }
    }

    // iOS says that a call is coming in, but not who it is
    func callObserver(_ o: CXCallObserver, callChanged call: CXCall) {
        if !callAlerts || call.isOutgoing || call.hasConnected || call.hasEnded || rang.contains(call.uuid) { return }
        rang.insert(call.uuid)
        note("Phone", "Incoming call")
    }

    // ---------- Bluetooth ----------

    func scan() {
        guard let central, central.state == .poweredOn else { return }
        found = []
        problem = ""
        if link != .connected { link = .searching }
        central.scanForPeripherals(withServices: nil)
        attempt += 1
        let mine = attempt
        DispatchQueue.main.asyncAfter(deadline: .now() + 20) { [weak self] in
            guard let self, self.attempt == mine else { return }
            self.stopScan()
        }
    }
    func stopScan() {
        central?.stopScan()
        if link == .searching { link = device == nil ? .idle : .reconnecting }
    }

    func connect(_ p: CBPeripheral) {
        guard let central else { return }
        central.stopScan()
        if let old = device, old != p { central.cancelPeripheralConnection(old) }
        pipe = nil
        device = p
        p.delegate = self
        link = .connecting
        problem = ""
        central.connect(p)
        attempt += 1
        let mine = attempt
        DispatchQueue.main.asyncAfter(deadline: .now() + 15) { [weak self] in
            guard let self, self.attempt == mine, self.link == .connecting else { return }
            self.giveUp("Couldn't connect. Check that the bike screen is on and close to your phone.")
        }
    }

    private func giveUp(_ why: String) {
        let old = device
        device = nil
        pipe = nil
        link = .idle
        problem = why
        if let old { central?.cancelPeripheralConnection(old) }
        // after a moment, go back to looking for the screen that did work
        DispatchQueue.main.asyncAfter(deadline: .now() + 5) { [weak self] in
            guard let self, self.device == nil, self.link == .idle else { return }
            self.reconnect()
        }
    }

    func forget() {
        let old = device
        device = nil
        pipe = nil
        link = .idle
        problem = ""
        screenName = ""
        Store.d.removeObject(forKey: "screen")
        Store.d.removeObject(forKey: "screenName")
        if let old { central?.cancelPeripheralConnection(old) }
    }

    // Connects to the screen you used before. iOS keeps trying until it is switched on.
    private func reconnect() {
        guard let central, let saved = Store.d.string(forKey: "screen"), let id = UUID(uuidString: saved),
              let p = central.retrievePeripherals(withIdentifiers: [id]).first else { return }
        device = p
        p.delegate = self
        link = .reconnecting
        central.connect(p)
    }

    func centralManagerDidUpdateState(_ c: CBCentralManager) {
        pipe = nil
        switch c.state {
        case .poweredOn:
            link = .idle
            reconnect()
        case .unauthorized: link = .blocked
        default: link = .off
        }
    }
    func centralManager(_ c: CBCentralManager, didDiscover p: CBPeripheral, advertisementData: [String: Any], rssi: NSNumber) {
        let name = p.name ?? advertisementData[CBAdvertisementDataLocalNameKey] as? String ?? ""
        if name.isEmpty || found.contains(where: { $0.id == p.identifier }) { return }
        let services = advertisementData[CBAdvertisementDataServiceUUIDsKey] as? [CBUUID] ?? []
        let likely = services.contains(CBUUID(string: "FFE0")) || name == "Stem CAP"
        let new = Found(id: p.identifier, device: p, name: name, likely: likely)
        if likely { found.insert(new, at: 0) } else { found.append(new) }
    }
    func centralManager(_ c: CBCentralManager, didConnect p: CBPeripheral) {
        p.discoverServices([CBUUID(string: "FFE0")])
    }
    func centralManager(_ c: CBCentralManager, didFailToConnect p: CBPeripheral, error: Error?) {
        if p == device { giveUp("Couldn't connect. Try again.") }
    }
    func centralManager(_ c: CBCentralManager, didDisconnectPeripheral p: CBPeripheral, error: Error?) {
        guard p == device else { return }
        pipe = nil
        link = .reconnecting
        c.connect(p)
    }
    func peripheral(_ p: CBPeripheral, didDiscoverServices error: Error?) {
        guard p == device else { return }
        guard let s = p.services?.first else { giveUp("That isn't a Bike Dash screen. Pick another one."); return }
        p.discoverCharacteristics([CBUUID(string: "FFE1")], for: s)
    }
    func peripheral(_ p: CBPeripheral, didDiscoverCharacteristicsFor s: CBService, error: Error?) {
        guard p == device else { return }
        guard let c = s.characteristics?.first else { giveUp("That isn't a Bike Dash screen. Pick another one."); return }
        out = Data("\n".utf8)                            // clears any half-sent line
        waiting = false
        send("B", String(Int(battery)))
        sendWatts()
        sendTestSpeed()
        if !street.isEmpty { send("A", plain(street, 23)) }
        sentFacing = ""
        resendMap()
        pipe = c
        link = .connected
        problem = ""
        screenName = p.name ?? "Bike screen"
        Store.d.set(p.identifier.uuidString, forKey: "screen")
        Store.d.set(screenName, forKey: "screenName")
    }
}

// MARK: - Look

enum Look {
    static let back = Color(red: 0.02, green: 0.03, blue: 0.04)
    static let panel = Color(red: 0.09, green: 0.12, blue: 0.16)
    static let line = Color(red: 0.16, green: 0.20, blue: 0.25)
    static let blue = Color(red: 0.0, green: 0.64, blue: 1.0)
    static let bright = Color(red: 0.0, green: 0.90, blue: 1.0)
    static let grey = Color(red: 0.55, green: 0.59, blue: 0.62)
    static let green = Color(red: 0.20, green: 0.82, blue: 0.35)
    static let amber = Color(red: 1.0, green: 0.65, blue: 0.0)
    static func big(_ size: CGFloat) -> Font { Font.system(size: size, weight: .semibold).width(.condensed).monospacedDigit() }
}

struct Card<Content: View>: View {
    @ViewBuilder let content: Content
    var body: some View {
        content
            .frame(maxWidth: .infinity, alignment: .leading)
            .padding(16)
            .background(Look.panel, in: RoundedRectangle(cornerRadius: 16))
    }
}

struct BigButton: ButtonStyle {
    func makeBody(configuration: Configuration) -> some View {
        configuration.label
            .font(.headline)
            .foregroundColor(.black)
            .frame(maxWidth: .infinity)
            .padding(.vertical, 15)
            .background(Look.blue.opacity(configuration.isPressed ? 0.7 : 1), in: RoundedRectangle(cornerRadius: 14))
    }
}

extension LinkState {
    var title: String {
        switch self {
        case .off: return "Bluetooth is off"
        case .blocked: return "Bluetooth isn't allowed"
        case .idle: return "No screen connected"
        case .searching: return "Searching"
        case .connecting: return "Connecting"
        case .reconnecting: return "Looking for your screen"
        case .connected: return "Connected"
        }
    }
    var color: Color {
        switch self {
        case .connected: return Look.green
        case .searching, .connecting, .reconnecting: return Look.blue
        case .off, .blocked: return Look.amber
        case .idle: return Look.grey
        }
    }
}

// MARK: - Ride

struct Dial: View {
    let speed: Double                   // km/h
    let mph: Bool

    private var shown: Int { Int((mph ? speed / 1.609344 : speed).rounded()) }
    private var part: Double {          // the dial grows when you go faster than 80, like the one on the bike
        var top = 80.0
        while speed > top { top += 40 }
        return min(speed / top, 1)
    }

    var body: some View {
        ZStack {
            Circle()
                .trim(from: 0, to: 0.7)
                .stroke(Look.line, style: StrokeStyle(lineWidth: 16, dash: [9, 3]))
                .rotationEffect(.degrees(144))
            Circle()
                .trim(from: 0, to: 0.7 * part)
                .stroke(Look.blue, style: StrokeStyle(lineWidth: 16, dash: [9, 3]))
                .rotationEffect(.degrees(144))
                .animation(.easeOut(duration: 0.5), value: part)
            VStack(spacing: 0) {
                Text("\(shown)")
                    .font(Look.big(112))
                    .foregroundColor(.white)
                Text(mph ? "mph" : "km/h")
                    .font(.headline)
                    .foregroundColor(Look.grey)
            }
        }
        .frame(width: 280, height: 280)
        .accessibilityElement(children: .ignore)
        .accessibilityLabel("Speed")
        .accessibilityValue("\(shown) " + (mph ? "miles per hour" : "kilometres per hour"))
    }
}

struct Stat: View {
    let title: String
    let value: String
    let unit: String
    var body: some View {
        VStack(alignment: .leading, spacing: 2) {
            Text(title).font(.caption).foregroundColor(Look.grey)
            HStack(alignment: .firstTextBaseline, spacing: 4) {
                Text(value).font(Look.big(30)).foregroundColor(.white)
                Text(unit).font(.caption).foregroundColor(Look.grey)
            }
        }
        .frame(maxWidth: .infinity, alignment: .leading)
        .accessibilityElement(children: .combine)
    }
}

struct RideView: View {
    @ObservedObject var bike: Bike
    @State private var askReset = false

    private var per: Double { bike.mph ? 1.609344 : 1 }
    private var unit: String { bike.mph ? "mph" : "km/h" }
    private var average: Double { bike.rideTime > 5 ? bike.distance / bike.rideTime * 3.6 : 0 }
    private var time: String {
        let s = Int(bike.rideTime)
        return String(format: "%d:%02d", s / 3600, s / 60 % 60)
    }
    private var place: String {
        if bike.gpsBlocked { return "Location isn't allowed" }
        if bike.bars == 0 { return "Waiting for GPS" }
        return bike.street.isEmpty ? "Finding your street" : bike.street
    }

    var body: some View {
        NavigationStack {
            ScrollView {
                VStack(spacing: 16) {
                    NavigationLink { ScreenView(bike: bike) } label: { status }
                    Dial(speed: bike.speed, mph: bike.mph)
                        .padding(.top, 8)
                    Label(place, systemImage: "location.fill")
                        .font(.headline)
                        .foregroundColor(bike.bars == 0 ? Look.grey : .white)
                        .padding(.top, -34)
                    if bike.gpsBlocked { OpenSettings(text: "Allow Location to see your speed and streets.") }
                    trip
                    modes
                }
                .padding(16)
            }
            .background(Look.back.ignoresSafeArea())
            .navigationTitle("Ride")
            .navigationBarTitleDisplayMode(.inline)
        }
    }

    private var status: some View {
        HStack(spacing: 10) {
            Circle().fill(bike.link.color).frame(width: 10, height: 10)
            Text(bike.link.title).font(.subheadline.weight(.semibold)).foregroundColor(.white)
            Spacer()
            if bike.link == .idle { Text("Connect").font(.subheadline).foregroundColor(Look.blue) }
            Image(systemName: "chevron.right").font(.caption).foregroundColor(Look.grey)
        }
        .padding(.horizontal, 16)
        .padding(.vertical, 13)
        .background(Look.panel, in: Capsule())
    }

    private var trip: some View {
        Card {
            VStack(spacing: 14) {
                HStack {
                    Text("This trip").font(.headline).foregroundColor(.white)
                    Spacer()
                    Button("Reset") { askReset = true }.font(.subheadline).tint(Look.blue)
                }
                HStack {
                    Stat(title: "Distance", value: String(format: "%.1f", bike.distance / 1000 / per), unit: bike.mph ? "mi" : "km")
                    Stat(title: "Riding time", value: time, unit: "h")
                }
                HStack {
                    Stat(title: "Average", value: String(format: "%.0f", average / per), unit: unit)
                    Stat(title: "Top speed", value: String(format: "%.0f", bike.topSpeed / per), unit: unit)
                }
            }
        }
        .confirmationDialog("Reset this trip?", isPresented: $askReset, titleVisibility: .visible) {
            Button("Reset trip", role: .destructive) { bike.resetTrip() }
        } message: {
            Text("This clears the trip in the app. The trip on the bike screen has its own reset.")
        }
    }

    private var modes: some View {
        Card {
            VStack(alignment: .leading, spacing: 12) {
                Text("Mode on the screen").font(.headline).foregroundColor(.white)
                Picker("Mode", selection: $bike.mode) {
                    ForEach(1..<6, id: \.self) { Text("\($0)").tag($0) }
                }
                .pickerStyle(.segmented)
                Text("Shown on the screen only. It doesn't change your motor yet.").font(.caption).foregroundColor(Look.grey)
            }
        }
    }
}

// MARK: - Alerts

struct AlertsView: View {
    @ObservedObject var bike: Bike

    var body: some View {
        NavigationStack {
            List {
                Section {
                    Button { bike.note("Bike Dash", "Alerts are working") } label: {
                        Label("Send a test alert", systemImage: "paperplane.fill")
                    }
                    .disabled(bike.link != .connected)
                } footer: {
                    Text(bike.link == .connected ? "It should pop up on the bike screen straight away." : "Connect your screen first.")
                }
                Section("Show on the bike") {
                    Toggle("Incoming calls", isOn: $bike.callAlerts)
                    Toggle("Texts and emails", isOn: $bike.textAlerts)
                    NavigationLink("Set up texts and emails") { TextGuide(bike: bike) }
                }
                Section("Recent") {
                    if bike.alerts.isEmpty { Text("Nothing yet").foregroundColor(Look.grey) }
                    ForEach(bike.alerts) { a in
                        VStack(alignment: .leading, spacing: 3) {
                            HStack {
                                Text(a.from).font(.headline)
                                Spacer()
                                Text(a.time, style: .time).font(.caption).foregroundColor(Look.grey)
                            }
                            Text(a.text).font(.subheadline).foregroundColor(Look.grey)
                        }
                    }
                    if !bike.alerts.isEmpty { Button("Clear", role: .destructive) { bike.alerts = [] } }
                }
            }
            .look()
            .navigationTitle("Alerts")
        }
    }
}

struct Step: View {
    let number: Int
    let text: String
    var body: some View {
        HStack(alignment: .firstTextBaseline, spacing: 12) {
            Text("\(number)").font(Look.big(20)).foregroundColor(Look.blue).frame(width: 18)
            Text(text)
        }
    }
}

struct TextGuide: View {
    @ObservedObject var bike: Bike
    static let address = "http://127.0.0.1:8765"
    @State private var copied = false

    var body: some View {
        List {
            Section {
                Text("iPhone doesn't let apps read your texts. The Shortcuts app can pass them on, and you set that up once.")
                HStack {
                    Text("Ready to receive")
                    Spacer()
                    Image(systemName: bike.alertsReady ? "checkmark.circle.fill" : "exclamationmark.circle.fill")
                        .foregroundColor(bike.alertsReady ? Look.green : Look.amber)
                }
            }
            Section("Make the automation") {
                Step(number: 1, text: "Open Shortcuts, tap Automation, then the plus.")
                Step(number: 2, text: "Choose Message. For Message Contains, type one space. Choose Run Immediately and tap Next.")
                Step(number: 3, text: "Tap New Blank Automation and add the action Get Contents of URL.")
                Step(number: 4, text: "Paste the address below into the URL.")
                Button { UIPasteboard.general.string = TextGuide.address; copied = true } label: {
                    Label(copied ? "Copied" : "Copy the address", systemImage: copied ? "checkmark" : "doc.on.doc")
                }
                Step(number: 5, text: "Open the arrow. Set Method to POST and Request Body to JSON.")
                Step(number: 6, text: "Add a text field called from. For its value pick Shortcut Input, tap it, and choose Sender.")
                Step(number: 7, text: "Add a text field called msg. For its value pick Shortcut Input, tap it, and choose Content.")
                Step(number: 8, text: "Tap Done. Ask someone to text you.")
            }
            Section {
                Text("For emails, do the same but choose Email in step 2.")
                Text("Bike Dash has to be open or running in the background.")
                Text("Other apps, like WhatsApp and Instagram, can't be passed on this way.")
            }
            .foregroundColor(Look.grey)
        }
        .look()
        .navigationTitle("Texts and emails")
        .navigationBarTitleDisplayMode(.inline)
    }
}

// MARK: - The bike screen

struct OpenSettings: View {
    let text: String
    @Environment(\.openURL) private var openURL
    var body: some View {
        Card {
            VStack(alignment: .leading, spacing: 12) {
                Text(text).foregroundColor(.white)
                Button("Open iPhone Settings") {
                    if let url = URL(string: UIApplication.openSettingsURLString) { openURL(url) }
                }
                .buttonStyle(BigButton())
            }
        }
    }
}

struct ScreenView: View {
    @ObservedObject var bike: Bike
    @State private var askForget = false

    var body: some View {
        List {
            Section {
                HStack(spacing: 12) {
                    Circle().fill(bike.link.color).frame(width: 12, height: 12)
                    VStack(alignment: .leading, spacing: 2) {
                        Text(bike.link.title).font(.headline)
                        if !bike.screenName.isEmpty { Text(bike.screenName).font(.subheadline).foregroundColor(Look.grey) }
                    }
                    Spacer()
                    if bike.link == .searching || bike.link == .connecting { ProgressView() }
                }
                if !bike.problem.isEmpty { Text(bike.problem).foregroundColor(Look.amber) }
            } footer: {
                if bike.link == .reconnecting { Text("Switch your bike screen on. It connects by itself.") }
                if bike.link == .off { Text("Turn Bluetooth on in Control Centre.") }
            }
            if bike.link == .blocked {
                Section { OpenSettings(text: "Allow Bluetooth so the app can talk to your bike screen.") }
            }
            if bike.link != .connected && bike.link != .off && bike.link != .blocked {
                Section {
                    Button { bike.scan() } label: { Label("Search for a screen", systemImage: "magnifyingglass") }
                        .disabled(bike.link == .searching || bike.link == .connecting)
                    ForEach(bike.found) { f in
                        Button { bike.connect(f.device) } label: {
                            HStack {
                                Text(f.name).foregroundColor(.white)
                                Spacer()
                                if f.likely { Text("Bike screen").font(.caption).foregroundColor(Look.green) }
                            }
                        }
                    }
                } footer: {
                    Text("Your screen has the green label. If it isn't in the list, switch the bike screen off and on.")
                }
            }
            Section { NavigationLink("Something isn't working") { CheckView(bike: bike) } }
            if !bike.screenName.isEmpty {
                Section {
                    Button("Forget this screen", role: .destructive) { askForget = true }
                }
            }
        }
        .look()
        .navigationTitle("Bike screen")
        .navigationBarTitleDisplayMode(.inline)
        .confirmationDialog("Forget this screen?", isPresented: $askForget, titleVisibility: .visible) {
            Button("Forget", role: .destructive) { bike.forget() }
        } message: {
            Text("The app won't connect to it by itself any more.")
        }
        .onDisappear { bike.stopScan() }
    }
}

struct Check: View {
    let good: Bool
    let title: String
    let help: String
    var body: some View {
        HStack(alignment: .top, spacing: 12) {
            Image(systemName: good ? "checkmark.circle.fill" : "exclamationmark.circle.fill")
                .foregroundColor(good ? Look.green : Look.amber)
            VStack(alignment: .leading, spacing: 3) {
                Text(title)
                if !good { Text(help).font(.subheadline).foregroundColor(Look.grey) }
            }
        }
        .accessibilityElement(children: .combine)
        .accessibilityValue(good ? "Good" : "Needs attention")
    }
}

struct CheckView: View {
    @ObservedObject var bike: Bike

    var body: some View {
        List {
            Section("Checks") {
                Check(good: bike.link != .off && bike.link != .blocked, title: "Bluetooth is on", help: "Turn it on and allow it for Bike Dash.")
                Check(good: bike.link == .connected, title: "Screen is connected", help: "Switch the bike screen on and keep your phone close.")
                Check(good: !bike.gpsBlocked, title: "Location is allowed", help: "Allow it in iPhone Settings, Bike Dash, Location.")
                Check(good: bike.bars >= 2, title: "GPS is good", help: "Go outside or near a window. It can take a minute.")
                Check(good: bike.mapGood, title: "Streets are ready", help: bike.mapInfo)
            }
            Section {
                Button("Send a test alert") { bike.note("Bike Dash", "Alerts are working") }
                    .disabled(bike.link != .connected)
                Button("Send the map again") { bike.resendMap() }
                    .disabled(bike.link != .connected)
                HStack {
                    Text("Messages sent")
                    Spacer()
                    Text("\(bike.sent)").monospacedDigit().foregroundColor(Look.grey)
                }
            } header: {
                Text("Try it")
            } footer: {
                Text("If everything above is green but the bike screen shows nothing, open Settings on the bike screen. The bottom line should say \u{201C}Phone: OK\u{201D}. If it doesn't, check the wire from TXD to pin 19.")
            }
        }
        .look()
        .navigationTitle("Checks")
        .navigationBarTitleDisplayMode(.inline)
    }
}

// MARK: - Settings

struct SettingsView: View {
    @ObservedObject var bike: Bike
    private var version: String { Bundle.main.object(forInfoDictionaryKey: "CFBundleShortVersionString") as? String ?? "" }

    var body: some View {
        NavigationStack {
            Form {
                Section {
                    NavigationLink { ScreenView(bike: bike) } label: {
                        HStack {
                            Text("Bike screen")
                            Spacer()
                            Text(bike.link.title).foregroundColor(Look.grey)
                        }
                    }
                }
                Section("Units") {
                    Picker("Speed", selection: $bike.mph) {
                        Text("km/h").tag(false)
                        Text("mph").tag(true)
                    }
                    .pickerStyle(.segmented)
                }
                Section {
                    VStack(alignment: .leading) {
                        Text("Battery \(Int(bike.battery))%")
                        Slider(value: $bike.battery, in: 0...100, step: 1).accessibilityLabel("Battery")
                    }
                    Toggle("Estimate watts from speed", isOn: $bike.estimate)
                } header: {
                    Text("Bike")
                } footer: {
                    Text("The screen isn't connected to your bike's controller yet, so you set the battery by hand and the watts are an estimate.")
                }
                Section("Map") {
                    HStack {
                        Text("Streets")
                        Spacer()
                        Text(bike.mapInfo).foregroundColor(Look.grey)
                    }
                    Toggle("Turn with the compass when stopped", isOn: $bike.useCompass)
                }
                Section {
                    Toggle("Keep the phone awake", isOn: $bike.keepAwake)
                    NavigationLink("Try it without riding") { TryView(bike: bike) }
                } header: {
                    Text("App")
                }
                Section("Help") {
                    NavigationLink("Something isn't working") { CheckView(bike: bike) }
                    NavigationLink("Privacy, safety and credits") { AboutView() }
                    HStack {
                        Text("Version")
                        Spacer()
                        Text(version).foregroundColor(Look.grey)
                    }
                }
            }
            .look()
            .navigationTitle("Settings")
        }
    }
}

struct TryView: View {
    @ObservedObject var bike: Bike
    private var fake: Binding<Bool> { Binding(get: { !bike.useGPS }, set: { bike.useGPS = !$0 }) }

    var body: some View {
        Form {
            Section {
                Toggle("Use a pretend speed", isOn: fake)
                if !bike.useGPS {
                    VStack(alignment: .leading) {
                        Text("\(Int(bike.testSpeed)) km/h")
                        Slider(value: $bike.testSpeed, in: 0...120, step: 1).accessibilityLabel("Pretend speed")
                    }
                }
            } footer: {
                Text("Turn this off before you ride, or the screen shows the wrong speed.")
            }
            if !bike.estimate {
                Section("Pretend watts") {
                    Text("\(Int(bike.testWatts)) W")
                    Slider(value: $bike.testWatts, in: 0...5000, step: 50).accessibilityLabel("Pretend watts")
                }
            }
        }
        .look()
        .navigationTitle("Try it")
        .navigationBarTitleDisplayMode(.inline)
    }
}

struct AboutView: View {
    var body: some View {
        List {
            Section("Safety") {
                Text("Set everything up before you ride. Don't use your phone while riding, and follow your local road rules. The speed comes from GPS and can be late or wrong.")
            }
            Section("Privacy") {
                Text("Bike Dash has no account and no ads. Your trips, alerts and settings stay on this phone.")
                Text("To show streets, the app downloads map squares around you from OpenFreeMap. If the map doesn't know your street, it asks Apple for the name.")
            }
            Section("Credits") {
                Text("Map: OpenFreeMap © OpenMapTiles. Data from OpenStreetMap.")
                Text("Letters on the bike screen: Barlow, SIL Open Font License.")
            }
        }
        .look()
        .navigationTitle("About")
        .navigationBarTitleDisplayMode(.inline)
    }
}

// MARK: - Welcome

struct WelcomeView: View {
    let done: () -> Void
    @State private var page = 0

    var body: some View {
        VStack {
            TabView(selection: $page) {
                WelcomePage(icon: "gauge.medium", title: "Welcome to Bike Dash",
                            text: "Your phone sends speed, streets and alerts to the screen on your bike.").tag(0)
                WelcomePage(icon: "location.fill", title: "Two questions from iPhone",
                            text: "Allow Location for your speed and the map. Allow Bluetooth to reach the screen. Nothing works without them.").tag(1)
                WelcomePage(icon: "hand.raised.fill", title: "Eyes on the road",
                            text: "Set things up before you ride and leave your phone alone while you're moving.").tag(2)
            }
            .tabViewStyle(.page(indexDisplayMode: .always))
            Button(page < 2 ? "Continue" : "Get started") {
                if page < 2 { withAnimation { page += 1 } } else { done() }
            }
            .buttonStyle(BigButton())
            .padding(24)
        }
        .background(Look.back.ignoresSafeArea())
    }
}

struct WelcomePage: View {
    let icon: String
    let title: String
    let text: String
    var body: some View {
        VStack(spacing: 20) {
            Image(systemName: icon).font(.system(size: 64)).foregroundColor(Look.blue)
            Text(title).font(.largeTitle.weight(.bold)).foregroundColor(.white)
            Text(text).font(.title3).foregroundColor(Look.grey)
        }
        .multilineTextAlignment(.center)
        .padding(32)
    }
}

// MARK: - App

extension View {
    func look() -> some View {
        self.scrollContentBackground(.hidden)
            .background(Look.back.ignoresSafeArea())
    }
}

struct ContentView: View {
    @StateObject private var bike = Bike()
    @Environment(\.scenePhase) private var phase
    @AppStorage("welcomed") private var welcomed = false

    var body: some View {
        Group {
            if welcomed { tabs } else { WelcomeView { welcomed = true } }
        }
        .tint(Look.blue)
        .preferredColorScheme(.dark)
    }

    private var tabs: some View {
        TabView {
            RideView(bike: bike).tabItem { Label("Ride", systemImage: "gauge.medium") }
            AlertsView(bike: bike).tabItem { Label("Alerts", systemImage: "bell.fill") }
            SettingsView(bike: bike).tabItem { Label("Settings", systemImage: "gearshape.fill") }
        }
        .onAppear {
            bike.start()
            UIApplication.shared.isIdleTimerDisabled = bike.keepAwake
        }
        .onChange(of: bike.keepAwake) { on in UIApplication.shared.isIdleTimerDisabled = on }
        .onChange(of: bike.link) { now in
            if now == .connected { UINotificationFeedbackGenerator().notificationOccurred(.success) }
        }
        .onChange(of: phase) { now in if now == .active { bike.wake() } }
    }
}

@main
struct DashApp: App {
    var body: some Scene { WindowGroup { ContentView() } }
}
