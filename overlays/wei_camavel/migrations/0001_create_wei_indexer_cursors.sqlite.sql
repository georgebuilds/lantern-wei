CREATE TABLE wei_indexer_cursors (
  event_name       TEXT NOT NULL,
  contract_address TEXT NOT NULL,
  block_number     INTEGER NOT NULL CHECK (block_number >= 0),
  block_hash       TEXT NOT NULL,
  PRIMARY KEY (event_name, contract_address)
);
