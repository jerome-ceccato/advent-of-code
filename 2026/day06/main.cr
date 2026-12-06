struct Point
  getter x, y

  def initialize(@x : Int32, @y : Int32)
  end

  def +(other : self) : self
    Point.new(x + other.x, y + other.y)
  end

  def -(other : self) : self
    Point.new(x - other.x, y - other.y)
  end
end

def set_connection(contents : Hash(String, Array(String)), a : String, b : String)
  if !contents.has_key?(a)
    contents[a] = Array(String).new
  end
  if !contents.has_key?(b)
    contents[b] = Array(String).new
  end
  contents[a] << b
  contents[b] << a
end

def read_input(path : String) : Hash(String, Array(String))
  contents = Hash(String, Array(String)).new
  File.read_lines(path).each do |line|
    connections = line.split("-")
    connections[1].split(",").each do |right|
      set_connection(contents, connections[0], right)
    end
  end

  return contents
end

def find_matching(data : Hash(String, Array(String)), connections : Int32) : Array(String)
  results = Array(String).new
  data.each do |k, v|
    if v.size == connections
      results << k
    end
  end
  return results
end

def search_middle(data : Hash(String, Array(String))) : String
  visited = Set(String).new
  queue = find_matching(data, 2).to_set
  next_queue = Set(String).new

  while queue.size > 1
    queue.each do |point|
      if !visited.includes?(point)
        visited << point
        data[point].each do |other|
          if !visited.includes?(other)
            next_queue << other
          end
        end
      end
    end
    queue = next_queue
    next_queue = Set(String).new
  end

  return queue.first
end

Invalid = Point.new(-10000, -10000)

def find_offset(map : Hash(String, Point), known_points : Hash(String, Point)) : Point
  offset = Invalid
  known_points.each do |k, v|
    if offset == Invalid
      offset = v - map[k]
    elsif offset != (v - map[k])
      return Invalid
    end
  end
  return offset
end

def try_all_maps(data : Hash(String, Array(String)), known_points : Hash(String, Point), target : String) : Point
  corners = find_matching(data, 2)
  corners.each do |s|
    [0, 1].each do |rot|
      map = create_map(data, s, rot)
      offset = find_offset(map, known_points)
      if offset != Invalid
        return map[target] + offset
      end
    end
  end
  return Invalid
end

def create_map(data : Hash(String, Array(String)), start : String, rotation : Int32) : Hash(String, Point)
  size = Math.isqrt(data.size)
  lookup = Hash(String, Point).new
  map = Hash(Point, String).new

  map[Point.new(0, 0)] = start
  map[Point.new(0, 1)] = data[start][rotation]
  map[Point.new(1, 0)] = data[start][1 - rotation]
  map.each { |k, v| lookup[v] = k }

  queue = Deque(Point).new
  queue.push(Point.new(0, 1))
  queue.push(Point.new(1, 0))

  # Fill edges
  while !queue.empty?
    current = queue.shift
    connections = data[map[current]]

    connections.each do |neighbor|
      if !lookup.has_key?(neighbor)
        nconn = data[neighbor]
        if nconn.size <= 3
          next_p = Point.new(-1, -1)
          if current.x == size - 1
            next_p = Point.new(current.x, current.y + 1)
          elsif current.y == size - 1
            next_p = Point.new(current.x + 1, current.y)
          elsif current.x == 0
            next_p = Point.new(0, current.y + 1)
          elsif current.y == 0
            next_p = Point.new(current.x + 1, 0)
          end

          map[next_p] = neighbor
          lookup[neighbor] = next_p
          queue.push(next_p)
        end
      end
    end
  end

  data[map[Point.new(0, 1)]].each do |other|
    if !lookup.has_key?(other)
      map[Point.new(1, 1)] = other
      lookup[other] = Point.new(1, 1)
    end
  end

  queue.push(Point.new(1, 1))
  # Fill inside
  while !queue.empty?
    current = queue.shift
    connections = data[map[current]]

    connections.each do |neighbor|
      if !lookup.has_key?(neighbor)
        known_neighbors = Array(Point).new
        data[neighbor].each do |other|
          if lookup.has_key?(other)
            known_neighbors << lookup[other]
          end
        end
        next_p = Point.new(Math.max(known_neighbors[0].x, known_neighbors[1].x),
          Math.max(known_neighbors[0].y, known_neighbors[1].y))
        map[next_p] = neighbor
        lookup[neighbor] = next_p
        queue.push(next_p)
      end
    end
  end

  return lookup
end

data = read_input("input")
puts search_middle(data)

known_points = {
  "1" => Point.new(47, 30),
  "2" => Point.new(29, 59),
  "3" => Point.new(56, 35),
}

point = try_all_maps(data, known_points, "2026")
print point.x, ",", point.y, "\n"
