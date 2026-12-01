-- Store releases.tested_with as a version_multirange instead of int[][].
-- A version is an int[] (9.4.8 is '{9,4,8}').

-- Step 1. Create a range type over int[]. Postgres also creates version_multirange for us.
DO $$
BEGIN
  CREATE TYPE version_range AS RANGE (subtype = int[]);
EXCEPTION
  WHEN duplicate_object THEN NULL;
END
$$;

-- Step 2. Conversion function.
-- An old value is '{}', '{9,6,1}' or '{{9,4,8},{9,6,4}}'.
-- Each version v becomes the range [v, v].
CREATE OR REPLACE FUNCTION flora_tmp_tested_with_to_multirange(old_tested_with int[])
RETURNS version_multirange
LANGUAGE plpgsql
IMMUTABLE
AS $$
DECLARE
  new_tested_with version_multirange := '{}';
  one_version int[];
BEGIN
  IF array_ndims(old_tested_with) IS NULL THEN
    RETURN new_tested_with;
  END IF;

  IF array_ndims(old_tested_with) = 1 THEN
    RETURN version_multirange(version_range(old_tested_with, old_tested_with, '[]'));
  END IF;

  FOREACH one_version SLICE 1 IN ARRAY old_tested_with LOOP
    new_tested_with := new_tested_with
      + version_multirange(version_range(one_version, one_version, '[]'));
  END LOOP;

  RETURN new_tested_with;
END;
$$;

-- Step 3. Change the column type.
DO $$
DECLARE
  current_type regtype;
BEGIN
  SELECT atttypid INTO current_type
  FROM pg_attribute
  WHERE attrelid = 'releases'::regclass
    AND attname = 'tested_with';

  IF current_type = 'int[]'::regtype THEN
    ALTER TABLE releases
      ALTER COLUMN tested_with TYPE version_multirange
      USING flora_tmp_tested_with_to_multirange(tested_with);
  END IF;
END
$$;

-- Step 4. Drop the conversion function.
DROP FUNCTION IF EXISTS flora_tmp_tested_with_to_multirange(int[]);
