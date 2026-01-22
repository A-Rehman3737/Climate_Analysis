# ============================================================================
# Climate Data Analysis System - User Authentication Module
# ============================================================================
# Purpose: Secure user authentication and authorization system
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(digest)
library(DBI)
library(RSQLite)

# Initialize authentication database
init_auth_db <- function(db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)

  # Create users table
  dbExecute(conn, "
    CREATE TABLE IF NOT EXISTS users (
      user_id INTEGER PRIMARY KEY AUTOINCREMENT,
      username TEXT UNIQUE NOT NULL,
      password_hash TEXT NOT NULL,
      role TEXT NOT NULL CHECK(role IN ('admin', 'analyst', 'viewer')),
      email TEXT,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      last_login TIMESTAMP,
      is_active INTEGER DEFAULT 1
    )
  ")

  # Create sessions table
  dbExecute(conn, "
    CREATE TABLE IF NOT EXISTS sessions (
      session_id TEXT PRIMARY KEY,
      user_id INTEGER,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      expires_at TIMESTAMP,
      FOREIGN KEY (user_id) REFERENCES users(user_id)
    )
  ")

  # Create audit log table
  dbExecute(conn, "
    CREATE TABLE IF NOT EXISTS audit_log (
      log_id INTEGER PRIMARY KEY AUTOINCREMENT,
      user_id INTEGER,
      action TEXT,
      timestamp TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      ip_address TEXT,
      FOREIGN KEY (user_id) REFERENCES users(user_id)
    )
  ")

  dbDisconnect(conn)
  cat("Authentication database initialized successfully.\n")
}

# Hash password using SHA-256
hash_password <- function(password, salt = NULL) {
  if (is.null(salt)) {
    salt <- paste0(sample(c(letters, LETTERS, 0:9), 16, replace = TRUE), collapse = "")
  }
  hash <- digest(paste0(salt, password), algo = "sha256")
  return(paste0(salt, ":", hash))
}

# Verify password
verify_password <- function(password, stored_hash) {
  parts <- strsplit(stored_hash, ":")[[1]]
  salt <- parts[1]
  expected_hash <- parts[2]
  actual_hash <- digest(paste0(salt, password), algo = "sha256")
  return(actual_hash == expected_hash)
}

# Register new user
register_user <- function(username, password, role, email = NULL, db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)

  tryCatch({
    password_hash <- hash_password(password)

    dbExecute(conn,
      "INSERT INTO users (username, password_hash, role, email) VALUES (?, ?, ?, ?)",
      params = list(username, password_hash, role, email)
    )

    dbDisconnect(conn)
    cat("User", username, "registered successfully with role:", role, "\n")
    return(TRUE)
  }, error = function(e) {
    dbDisconnect(conn)
    cat("Error registering user:", e$message, "\n")
    return(FALSE)
  })
}

# Authenticate user
authenticate_user <- function(username, password, db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)

  tryCatch({
    user <- dbGetQuery(conn,
      "SELECT * FROM users WHERE username = ? AND is_active = 1",
      params = list(username)
    )

    if (nrow(user) == 0) {
      dbDisconnect(conn)
      return(list(success = FALSE, message = "Invalid credentials"))
    }

    if (verify_password(password, user$password_hash)) {
      # Update last login
      dbExecute(conn,
        "UPDATE users SET last_login = CURRENT_TIMESTAMP WHERE user_id = ?",
        params = list(user$user_id)
      )

      # Create session
      session_id <- digest(paste0(username, Sys.time(), runif(1)), algo = "md5")
      expires_at <- format(Sys.time() + 3600 * 8, "%Y-%m-%d %H:%M:%S") # 8 hours

      dbExecute(conn,
        "INSERT INTO sessions (session_id, user_id, expires_at) VALUES (?, ?, ?)",
        params = list(session_id, user$user_id, expires_at)
      )

      # Log authentication
      log_audit(user$user_id, "LOGIN", db_path)

      dbDisconnect(conn)
      return(list(
        success = TRUE,
        user_id = user$user_id,
        username = user$username,
        role = user$role,
        session_id = session_id
      ))
    } else {
      dbDisconnect(conn)
      return(list(success = FALSE, message = "Invalid credentials"))
    }
  }, error = function(e) {
    dbDisconnect(conn)
    return(list(success = FALSE, message = paste("Authentication error:", e$message)))
  })
}

# Validate session
validate_session <- function(session_id, db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)

  tryCatch({
    session <- dbGetQuery(conn,
      "SELECT s.*, u.username, u.role
       FROM sessions s
       JOIN users u ON s.user_id = u.user_id
       WHERE s.session_id = ? AND s.expires_at > CURRENT_TIMESTAMP",
      params = list(session_id)
    )

    dbDisconnect(conn)

    if (nrow(session) > 0) {
      return(list(
        valid = TRUE,
        user_id = session$user_id,
        username = session$username,
        role = session$role
      ))
    } else {
      return(list(valid = FALSE))
    }
  }, error = function(e) {
    dbDisconnect(conn)
    return(list(valid = FALSE, error = e$message))
  })
}

# Check authorization based on role
authorize <- function(session_id, required_role, db_path = "data/users.db") {
  session <- validate_session(session_id, db_path)

  if (!session$valid) {
    return(list(authorized = FALSE, message = "Invalid session"))
  }

  role_hierarchy <- list(admin = 3, analyst = 2, viewer = 1)

  user_level <- role_hierarchy[[session$role]]
  required_level <- role_hierarchy[[required_role]]

  if (user_level >= required_level) {
    return(list(authorized = TRUE, user = session))
  } else {
    return(list(authorized = FALSE, message = "Insufficient permissions"))
  }
}

# Logout user
logout_user <- function(session_id, db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)

  tryCatch({
    session <- validate_session(session_id, db_path)
    if (session$valid) {
      log_audit(session$user_id, "LOGOUT", db_path)
    }

    dbExecute(conn,
      "DELETE FROM sessions WHERE session_id = ?",
      params = list(session_id)
    )

    dbDisconnect(conn)
    cat("User logged out successfully.\n")
    return(TRUE)
  }, error = function(e) {
    dbDisconnect(conn)
    cat("Logout error:", e$message, "\n")
    return(FALSE)
  })
}

# Log audit event
log_audit <- function(user_id, action, db_path = "data/users.db", ip_address = "127.0.0.1") {
  conn <- dbConnect(SQLite(), db_path)

  tryCatch({
    dbExecute(conn,
      "INSERT INTO audit_log (user_id, action, ip_address) VALUES (?, ?, ?)",
      params = list(user_id, action, ip_address)
    )
    dbDisconnect(conn)
  }, error = function(e) {
    dbDisconnect(conn)
    cat("Audit log error:", e$message, "\n")
  })
}

# Get user list (admin only)
get_users <- function(db_path = "data/users.db") {
  conn <- dbConnect(SQLite(), db_path)
  users <- dbGetQuery(conn, "SELECT user_id, username, role, email, created_at, last_login, is_active FROM users")
  dbDisconnect(conn)
  return(users)
}

# Create default users
create_default_users <- function(db_path = "data/users.db") {
  register_user("admin", "admin123", "admin", "admin@earthscape.org", db_path)
  register_user("analyst1", "analyst123", "analyst", "analyst1@earthscape.org", db_path)
  register_user("viewer1", "viewer123", "viewer", "viewer1@earthscape.org", db_path)
}

cat("Authentication module loaded successfully.\n")
