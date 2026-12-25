package io.scalaland.chimney.fixtures.wide

// Wide enough for a derived transformation to hit the JVM's 64 KiB method size limit if its code grows too much per
// field.

// format: off
case class Wide30Strings(
  f1: String, f2: String, f3: String, f4: String, f5: String, f6: String, f7: String, f8: String, f9: String, f10: String,
  f11: String, f12: String, f13: String, f14: String, f15: String, f16: String, f17: String, f18: String, f19: String, f20: String,
  f21: String, f22: String, f23: String, f24: String, f25: String, f26: String, f27: String, f28: String, f29: String, f30: String
)
object Wide30Strings {
  def apply(field: Int => String): Wide30Strings = Wide30Strings(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30)
  )
}

case class Wide30Ints(
  f1: Int, f2: Int, f3: Int, f4: Int, f5: Int, f6: Int, f7: Int, f8: Int, f9: Int, f10: Int,
  f11: Int, f12: Int, f13: Int, f14: Int, f15: Int, f16: Int, f17: Int, f18: Int, f19: Int, f20: Int,
  f21: Int, f22: Int, f23: Int, f24: Int, f25: Int, f26: Int, f27: Int, f28: Int, f29: Int, f30: Int
)
object Wide30Ints {
  def apply(field: Int => Int): Wide30Ints = Wide30Ints(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30)
  )
}

case class Wide30Longs(
  f1: Long, f2: Long, f3: Long, f4: Long, f5: Long, f6: Long, f7: Long, f8: Long, f9: Long, f10: Long,
  f11: Long, f12: Long, f13: Long, f14: Long, f15: Long, f16: Long, f17: Long, f18: Long, f19: Long, f20: Long,
  f21: Long, f22: Long, f23: Long, f24: Long, f25: Long, f26: Long, f27: Long, f28: Long, f29: Long, f30: Long
)
object Wide30Longs {
  def apply(field: Int => Long): Wide30Longs = Wide30Longs(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30)
  )
}

case class Wide100Strings(
  f1: String, f2: String, f3: String, f4: String, f5: String, f6: String, f7: String, f8: String, f9: String, f10: String,
  f11: String, f12: String, f13: String, f14: String, f15: String, f16: String, f17: String, f18: String, f19: String, f20: String,
  f21: String, f22: String, f23: String, f24: String, f25: String, f26: String, f27: String, f28: String, f29: String, f30: String,
  f31: String, f32: String, f33: String, f34: String, f35: String, f36: String, f37: String, f38: String, f39: String, f40: String,
  f41: String, f42: String, f43: String, f44: String, f45: String, f46: String, f47: String, f48: String, f49: String, f50: String,
  f51: String, f52: String, f53: String, f54: String, f55: String, f56: String, f57: String, f58: String, f59: String, f60: String,
  f61: String, f62: String, f63: String, f64: String, f65: String, f66: String, f67: String, f68: String, f69: String, f70: String,
  f71: String, f72: String, f73: String, f74: String, f75: String, f76: String, f77: String, f78: String, f79: String, f80: String,
  f81: String, f82: String, f83: String, f84: String, f85: String, f86: String, f87: String, f88: String, f89: String, f90: String,
  f91: String, f92: String, f93: String, f94: String, f95: String, f96: String, f97: String, f98: String, f99: String, f100: String
)
object Wide100Strings {
  def apply(field: Int => String): Wide100Strings = Wide100Strings(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30),
    field(31), field(32), field(33), field(34), field(35), field(36), field(37), field(38), field(39), field(40),
    field(41), field(42), field(43), field(44), field(45), field(46), field(47), field(48), field(49), field(50),
    field(51), field(52), field(53), field(54), field(55), field(56), field(57), field(58), field(59), field(60),
    field(61), field(62), field(63), field(64), field(65), field(66), field(67), field(68), field(69), field(70),
    field(71), field(72), field(73), field(74), field(75), field(76), field(77), field(78), field(79), field(80),
    field(81), field(82), field(83), field(84), field(85), field(86), field(87), field(88), field(89), field(90),
    field(91), field(92), field(93), field(94), field(95), field(96), field(97), field(98), field(99), field(100)
  )
}

case class Wide100Ints(
  f1: Int, f2: Int, f3: Int, f4: Int, f5: Int, f6: Int, f7: Int, f8: Int, f9: Int, f10: Int,
  f11: Int, f12: Int, f13: Int, f14: Int, f15: Int, f16: Int, f17: Int, f18: Int, f19: Int, f20: Int,
  f21: Int, f22: Int, f23: Int, f24: Int, f25: Int, f26: Int, f27: Int, f28: Int, f29: Int, f30: Int,
  f31: Int, f32: Int, f33: Int, f34: Int, f35: Int, f36: Int, f37: Int, f38: Int, f39: Int, f40: Int,
  f41: Int, f42: Int, f43: Int, f44: Int, f45: Int, f46: Int, f47: Int, f48: Int, f49: Int, f50: Int,
  f51: Int, f52: Int, f53: Int, f54: Int, f55: Int, f56: Int, f57: Int, f58: Int, f59: Int, f60: Int,
  f61: Int, f62: Int, f63: Int, f64: Int, f65: Int, f66: Int, f67: Int, f68: Int, f69: Int, f70: Int,
  f71: Int, f72: Int, f73: Int, f74: Int, f75: Int, f76: Int, f77: Int, f78: Int, f79: Int, f80: Int,
  f81: Int, f82: Int, f83: Int, f84: Int, f85: Int, f86: Int, f87: Int, f88: Int, f89: Int, f90: Int,
  f91: Int, f92: Int, f93: Int, f94: Int, f95: Int, f96: Int, f97: Int, f98: Int, f99: Int, f100: Int
)
object Wide100Ints {
  def apply(field: Int => Int): Wide100Ints = Wide100Ints(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30),
    field(31), field(32), field(33), field(34), field(35), field(36), field(37), field(38), field(39), field(40),
    field(41), field(42), field(43), field(44), field(45), field(46), field(47), field(48), field(49), field(50),
    field(51), field(52), field(53), field(54), field(55), field(56), field(57), field(58), field(59), field(60),
    field(61), field(62), field(63), field(64), field(65), field(66), field(67), field(68), field(69), field(70),
    field(71), field(72), field(73), field(74), field(75), field(76), field(77), field(78), field(79), field(80),
    field(81), field(82), field(83), field(84), field(85), field(86), field(87), field(88), field(89), field(90),
    field(91), field(92), field(93), field(94), field(95), field(96), field(97), field(98), field(99), field(100)
  )
}

case class Wide100Longs(
  f1: Long, f2: Long, f3: Long, f4: Long, f5: Long, f6: Long, f7: Long, f8: Long, f9: Long, f10: Long,
  f11: Long, f12: Long, f13: Long, f14: Long, f15: Long, f16: Long, f17: Long, f18: Long, f19: Long, f20: Long,
  f21: Long, f22: Long, f23: Long, f24: Long, f25: Long, f26: Long, f27: Long, f28: Long, f29: Long, f30: Long,
  f31: Long, f32: Long, f33: Long, f34: Long, f35: Long, f36: Long, f37: Long, f38: Long, f39: Long, f40: Long,
  f41: Long, f42: Long, f43: Long, f44: Long, f45: Long, f46: Long, f47: Long, f48: Long, f49: Long, f50: Long,
  f51: Long, f52: Long, f53: Long, f54: Long, f55: Long, f56: Long, f57: Long, f58: Long, f59: Long, f60: Long,
  f61: Long, f62: Long, f63: Long, f64: Long, f65: Long, f66: Long, f67: Long, f68: Long, f69: Long, f70: Long,
  f71: Long, f72: Long, f73: Long, f74: Long, f75: Long, f76: Long, f77: Long, f78: Long, f79: Long, f80: Long,
  f81: Long, f82: Long, f83: Long, f84: Long, f85: Long, f86: Long, f87: Long, f88: Long, f89: Long, f90: Long,
  f91: Long, f92: Long, f93: Long, f94: Long, f95: Long, f96: Long, f97: Long, f98: Long, f99: Long, f100: Long
)
object Wide100Longs {
  def apply(field: Int => Long): Wide100Longs = Wide100Longs(
    field(1), field(2), field(3), field(4), field(5), field(6), field(7), field(8), field(9), field(10),
    field(11), field(12), field(13), field(14), field(15), field(16), field(17), field(18), field(19), field(20),
    field(21), field(22), field(23), field(24), field(25), field(26), field(27), field(28), field(29), field(30),
    field(31), field(32), field(33), field(34), field(35), field(36), field(37), field(38), field(39), field(40),
    field(41), field(42), field(43), field(44), field(45), field(46), field(47), field(48), field(49), field(50),
    field(51), field(52), field(53), field(54), field(55), field(56), field(57), field(58), field(59), field(60),
    field(61), field(62), field(63), field(64), field(65), field(66), field(67), field(68), field(69), field(70),
    field(71), field(72), field(73), field(74), field(75), field(76), field(77), field(78), field(79), field(80),
    field(81), field(82), field(83), field(84), field(85), field(86), field(87), field(88), field(89), field(90),
    field(91), field(92), field(93), field(94), field(95), field(96), field(97), field(98), field(99), field(100)
  )
}
// format: on
