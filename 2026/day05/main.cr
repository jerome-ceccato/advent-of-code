record Append, value : String
record Multiply, value : Int32
record Divide, value : Int32
record Replace, from : String, to : String
record Octal
record Backspace

alias Button = Append | Multiply | Divide | Replace | Octal | Backspace

def parse_button(raw : String) : Button
  if raw == "oct"
    return Octal.new
  elsif raw == "bksp"
    return Backspace.new
  elsif raw.starts_with?("*")
    return Multiply.new(raw[1..].to_i)
  elsif raw.starts_with?("/")
    return Divide.new(raw[1..].to_i)
  elsif raw.includes?("->")
    parts = raw.split("->")
    return Replace.new(parts[0], parts[1])
  else
    return Append.new(raw)
  end
end

def apply(state : String, button : Button) : String
  case button
  in Append
    if state == "0"
      return button.value
    else
      return state + button.value
    end
  in Multiply
    return (state.to_i * button.value).to_s
  in Divide
    return (state.to_i / button.value).to_i.to_s
  in Replace
    return state.gsub(button.from, button.to)
  in Octal
    return state.to_i.to_s(8)
  in Backspace
    if state.size <= 1
      return "0"
    else
      return state.delete_at(-1)
    end
  end
end

def read_input(path : String) : Array(Button)
  input = File.read(path)
  return input.scan(/\[([^]]+)\]/).map { |m| parse_button(m[1]) }
end

def rec_combine(values : Set(String), buttons : Array(Button), current : String, depth : Int32)
  if values.includes?(current) || current.size > 4
    return
  end
  values.add(current)
  if depth == 0
    return
  end

  buttons.each { |button|
    nxt = apply(current, button)
    rec_combine(values, buttons, nxt, depth - 1)
  }
end

def find_unique_combinations(buttons : Array(Button), depth : Int32) : Int32
  values = Set(String).new
  rec_combine(values, buttons, "0", depth)
  return values.reduce(0) { |acc, v| acc + v.to_i }
end

data = read_input("input")
puts find_unique_combinations(data, 3)
puts find_unique_combinations(data, 10000)
