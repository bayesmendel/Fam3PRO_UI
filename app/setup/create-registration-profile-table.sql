-- Run once against the same MariaDB database used by the app, before testing signup.
-- Existing users and user_base are not modified. DDL is never run automatically by the app.
CREATE TABLE IF NOT EXISTS registration_profiles (
  user VARCHAR(64) NOT NULL PRIMARY KEY,
  first_name VARCHAR(500) NOT NULL,
  last_name VARCHAR(500) NOT NULL,
  job_title VARCHAR(500) NOT NULL,
  organization VARCHAR(500) NOT NULL,
  street VARCHAR(500) NOT NULL,
  city VARCHAR(500) NOT NULL,
  state_region VARCHAR(500) NOT NULL,
  postal_code VARCHAR(500) NOT NULL,
  country VARCHAR(500) NOT NULL,
  telephone VARCHAR(40) NOT NULL,
  research_only TINYINT NOT NULL,
  software_agreement TINYINT NOT NULL,
  information_accurate TINYINT NOT NULL,
  accepted_at_utc VARCHAR(32) NOT NULL,
  agreement_url VARCHAR(500) NOT NULL,
  consent_version VARCHAR(100) NOT NULL,
  email_verified TINYINT NOT NULL
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;
