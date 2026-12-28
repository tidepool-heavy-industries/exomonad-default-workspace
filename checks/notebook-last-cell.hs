import qualified Project.Notebook as Notebook
observed <- Notebook.lastCell
case observed of
  Left problem -> display (show problem) >> pure ()
  Right Nothing -> display ("no settled notebook receipt" :: Text) >> pure ()
  Right (Just receipt) -> display receipt >> pure ()
