DELETE FROM affected_version_ranges;

DELETE FROM affected_packages;

DELETE FROM security_advisories;

CREATE UNIQUE INDEX
  ON security_advisories (hsec_id);

DO $$
BEGIN
  CREATE TYPE affected_component_kind AS ENUM ('repository_package', 'ghc_component');
EXCEPTION
  WHEN duplicate_object THEN NULL;
END
$$;

ALTER TABLE affected_packages
    ALTER COLUMN package_id DROP NOT NULL
  , ADD COLUMN component_kind affected_component_kind NOT NULL
  , ADD COLUMN namespace text
  , ADD COLUMN affected_component text NOT NULL
  , ADD CONSTRAINT affected_packages_namespace_matches_kind
      CHECK ((component_kind = 'ghc_component') = (namespace IS NULL))
  , DROP COLUMN declarations
  , ADD COLUMN declarations jsonb NOT NULL;

ALTER TABLE security_advisories
  DROP COLUMN pandoc;
