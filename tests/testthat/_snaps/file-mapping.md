# printing shows where each file goes and which are missing

    Code
      print(mapping)
    Message
      
      -- File Mapping --
      
      3 files mapped for deployment
      v 'ci.yml' > '.github/workflows/ci.yml'
      v 'lint.R' > '.lintr'
      x 'nope.txt' > 'a.txt' (local file not found)

---

    Code
      print(mapping, max_files = 1)
    Message
      
      -- File Mapping --
      
      3 files mapped for deployment
      v 'ci.yml' > '.github/workflows/ci.yml'
      i ... and 2 more files not shown

---

    Code
      print(file_mapping(quiet = TRUE))
    Message
      
      -- File Mapping --
      
      ! No files in mapping

