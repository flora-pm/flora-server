ALTER TABLE releases ADD COLUMN IF NOT EXISTS readme_path text;
ALTER TABLE releases ADD COLUMN IF NOT EXISTS changelog_path text;
