-- A database written by hand (or by another tool): TableGenerator writes generated/Tables.scala from it.
CREATE TABLE products (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  price_cents INTEGER NOT NULL,
  tags TEXT,
  stock INTEGER NOT NULL DEFAULT 0 CHECK (stock BETWEEN -2147483648 AND 2147483647),
  active INTEGER NOT NULL DEFAULT 1 CHECK ("active" IN (0, 1)),
  metadata ANY
) STRICT;

CREATE TABLE customers (
  id INTEGER PRIMARY KEY,
  email TEXT NOT NULL UNIQUE,
  "type" TEXT NOT NULL DEFAULT 'regular',
  "Display Name" VARCHAR(80)
);

CREATE TABLE order_items (
  order_id BLOB NOT NULL CHECK (length(order_id) = 16),
  position INT NOT NULL,
  product_id INTEGER NOT NULL REFERENCES products (id),
  quantity INTEGER NOT NULL CHECK (quantity BETWEEN -32768 AND 32767),
  weight REAL,
  PRIMARY KEY (order_id, position)
) STRICT;

CREATE TABLE events (
  at TEXT NOT NULL,
  payload BLOB,
  score NUMERIC
);
