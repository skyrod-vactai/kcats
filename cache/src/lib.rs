pub mod cache {
    use base64::prelude::BASE64_URL_SAFE_NO_PAD;
    use base64::Engine;
    use io::Error;
    use sha2::{self, Digest};
    use std::fs::{self, File};
    use std::io::{self, Read, Write};
    #[cfg(windows)]
    use std::os::windows::fs::{symlink_dir, symlink_file}; // For Windows
    use std::path::{Path, PathBuf};
    use uuid::Uuid;

    type Bytes = Vec<u8>;

    pub enum Key {
        Hash(Bytes),
        Alias(String),
    }

    #[derive(Clone, PartialEq, Debug)]
    pub struct Cache {
        path: PathBuf,
    }

    impl Cache {
        pub fn new(path: PathBuf) -> Result<Self, Error> {
            if path.exists() && path.is_dir() {
                fs::create_dir_all(&path)?;
                Ok(Cache { path })
            } else {
                Err(Error::new(io::ErrorKind::NotFound, "Cache dir not found"))
            }
        }

        fn path(&self, key: &Key) -> PathBuf {
            // Look up the file

            let filename = match key {
                Key::Hash(hash) => BASE64_URL_SAFE_NO_PAD.encode(hash),
                Key::Alias(word) => word.to_string(),
            };

            self.path.join(filename)
        }

        pub fn get(&self, key: &Key) -> Result<Bytes, Error> {
            let mut content = Bytes::new();
            fetch_link(self.path(key).as_path()).and_then(|mut f| f.read_to_end(&mut content))?;
            Ok(content)
        }

        pub fn put(&self, content: &Bytes, alias: Option<String>) -> Result<Bytes, Error> {
            let hash = sha2::Sha256::digest(content);
            let hashfilename = BASE64_URL_SAFE_NO_PAD.encode(hash);
            let target = self.path.join(hashfilename.clone());
            // only write the file if it doesn't exist
            if !target.exists() {
                let tmp = self.path.join(format!(".tmp_blob_{}", Uuid::new_v4()));
                std::fs::write(&tmp, content)?;
                if let Err(e) = std::fs::rename(&tmp, &target) {
                    let _ = fs::remove_file(&tmp);
                    return Err(e);
                }
            }

            // Create the alias if necessary
            if let Some(alias) = alias {
                let alias_path = self.path.join(PathBuf::from(alias.to_string()));
                create_link(Path::new(&hashfilename), alias_path.as_path())?;
            }
            Ok(hash.to_vec())
        }
    }

    enum Link {
        Manual,
        Symlink,
    }

    /// Determines the appropriate link type based on the operating system.
    fn get_link_type() -> Link {
        if cfg!(target_os = "linux")
            || cfg!(target_os = "macos")
            || cfg!(target_os = "windows")
            || cfg!(target_os = "android")
        {
            Link::Symlink
        } else if cfg!(target_os = "ios") {
            Link::Manual
        } else {
            panic!("Unsupported operating system for linking");
        }
    }

    /// Creates a link based on the specified link type.
    ///
    /// # Arguments
    /// * `target` - The target file or directory to link to.
    /// * `link_name` - The name of the symlink or link file to create.
    ///
    /// # Returns
    /// A `Result` indicating success or failure.
    fn create_link(target: &Path, link_name: &Path) -> io::Result<()> {
        //println!("Creating link from {:?} to {:?}", link_name, target);

        match get_link_type() {
            Link::Symlink => {
                #[cfg(unix)]
                {
                    let parent = link_name.parent().unwrap_or_else(|| Path::new("."));
                    let tmp_link = parent.join(format!(".tmp_link_{}", Uuid::new_v4()));
                    std::os::unix::fs::symlink(target, &tmp_link)?;
                    if let Err(e) = fs::rename(&tmp_link, link_name) {
                        let _ = fs::remove_file(&tmp_link);
                        return Err(e);
                    }
                }

                #[cfg(windows)]
                {
                    if link_name.exists() {
                        fs::remove_file(link_name)?;
                    }
                    if target.is_dir() {
                        std::os::windows::fs::symlink_dir(target, link_name)?
                    } else {
                        std::os::windows::fs::symlink_file(target, link_name)?
                    }
                }
            }

            Link::Manual => {
                if link_name.exists() {
                    fs::remove_file(link_name)?;
                }
                let mut link_file = File::create(link_name)?;
                let path = target.canonicalize()?;
                let target_path = path.to_str().ok_or(Error::new(
                    io::ErrorKind::Other,
                    "Failed to convert path to string",
                ))?;
                writeln!(link_file, "{}", target_path)?;
            }
        }
        Ok(())
    }

    /// Fetches the target of a link.
    ///
    /// # Arguments
    /// * `link_name` - The link file or symlink to fetch.
    ///
    /// # Returns
    /// A `Result` containing the target `File`.
    fn fetch_link(link_name: &Path) -> io::Result<File> {
        match get_link_type() {
            Link::Symlink => File::open(link_name),
            Link::Manual => {
                let mut link_file = File::open(link_name)?;
                let mut target_path = String::new();
                link_file.read_to_string(&mut target_path)?;
                File::open(target_path)
            }
        }
    }
}
