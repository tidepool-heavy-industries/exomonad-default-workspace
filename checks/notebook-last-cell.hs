import qualified Project.Notebook as Notebook
Notebook.lastCell >>= \case
  Left problem -> display (show problem)
  Right Nothing -> display ("no settled notebook receipt" :: Text)
  Right (Just receipt) -> display receipt
