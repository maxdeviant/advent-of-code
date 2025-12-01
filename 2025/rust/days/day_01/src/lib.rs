use std::str::FromStr;

use adventurous::Input;
use anyhow::{anyhow, Result};

#[derive(Debug, PartialEq, Clone, Copy)]
struct Rotation {
    direction: Direction,
    distance: usize,
}

impl FromStr for Rotation {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self> {
        let (direction, distance) = s.split_at(1);
        let direction = direction.parse()?;
        let distance = distance.parse()?;

        Ok(Self {
            direction,
            distance,
        })
    }
}

#[derive(Debug, PartialEq, Clone, Copy)]
enum Direction {
    Left,
    Right,
}

impl FromStr for Direction {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self> {
        match s {
            "L" => Ok(Self::Left),
            "R" => Ok(Self::Right),
            direction => Err(anyhow!("Invalid direction: {direction:?}")),
        }
    }
}

struct Dial {
    value: usize,
}

impl Dial {
    pub fn new(start: usize) -> Self {
        Self { value: start }
    }

    pub fn rotate(&mut self, rotation: &Rotation) {
        const MAX_VALUE: usize = 100;

        let distance = rotation.distance % MAX_VALUE;

        let value = match rotation.direction {
            Direction::Left => match self.value.checked_sub(distance) {
                Some(value) => value,
                None => MAX_VALUE - distance + self.value,
            },
            Direction::Right => self.value + distance,
        };

        self.value = value % MAX_VALUE;
    }
}

#[adventurous::part_one(answer = "969")]
pub fn part_one(input: &Input) -> Result<usize> {
    let mut dial = Dial::new(50);
    let mut password = 0;

    for rotation in input.traverse(Rotation::from_str)? {
        dial.rotate(&rotation);

        if dial.value == 0 {
            password += 1;
        }
    }

    Ok(password)
}

#[adventurous::part_two]
pub fn part_two(_input: &Input) -> Result<usize> {
    todo!()
}

#[cfg(test)]
mod tests {
    use indoc::indoc;
    use pretty_assertions::assert_eq;

    use super::*;

    adventurous::test_solutions!();

    #[test]
    fn test_part_one_sample_input() -> Result<()> {
        let input = indoc! {"
            L68
            L30
            R48
            L5
            R60
            L55
            L1
            L99
            R14
            L82
        "};

        assert_eq!(part_one(&Input::new(input.to_string()))?, 3);

        Ok(())
    }

    #[test]
    #[ignore = "not yet solved"]
    fn test_part_two_sample_input() -> Result<()> {
        let input = indoc! {"

        "};

        assert_eq!(part_two(&Input::new(input.to_string()))?, 0);

        Ok(())
    }
}
