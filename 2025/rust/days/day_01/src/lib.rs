use std::str::FromStr;

use adventurous::Input;
use anyhow::{anyhow, Result};

#[derive(Debug, PartialEq, Clone, Copy)]
struct Rotation {
    direction: Direction,
    distance: usize,
}

impl Rotation {
    #[cfg(test)]
    pub fn new(direction: Direction, distance: usize) -> Self {
        Self {
            direction,
            distance,
        }
    }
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

#[derive(Debug, PartialEq)]
struct Dial {
    value: usize,
    zero_clicks: usize,
}

impl Dial {
    pub fn new(start: usize) -> Self {
        Self {
            value: start,
            zero_clicks: 0,
        }
    }

    pub fn rotate(&mut self, rotation: &Rotation) {
        const MAX_VALUE: usize = 100;

        let full_rotations = rotation.distance / MAX_VALUE;
        let distance = rotation.distance % MAX_VALUE;

        self.zero_clicks += full_rotations;

        match rotation.direction {
            Direction::Left => {
                if self.value != 0 && distance >= self.value {
                    self.zero_clicks += 1;
                }

                self.value = (self.value + MAX_VALUE - distance) % MAX_VALUE;
            }
            Direction::Right => {
                if self.value + distance >= MAX_VALUE {
                    self.zero_clicks += 1;
                }

                self.value = (self.value + distance) % MAX_VALUE;
            }
        }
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

#[adventurous::part_two(answer = "5887")]
pub fn part_two(input: &Input) -> Result<usize> {
    let mut dial = Dial::new(50);

    for rotation in input.traverse(Rotation::from_str)? {
        dial.rotate(&rotation);
    }

    Ok(dial.zero_clicks)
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
    fn test_part_two_sample_input() -> Result<()> {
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

        assert_eq!(part_two(&Input::new(input.to_string()))?, 6);

        Ok(())
    }

    #[test]
    fn test_part_two_steps() {
        use Direction::*;

        let mut dial = Dial::new(50);

        dial.rotate(&Rotation::new(Left, 68));
        assert_eq!(
            dial,
            Dial {
                value: 82,
                zero_clicks: 1,
            }
        );

        dial.rotate(&Rotation::new(Left, 30));
        assert_eq!(
            dial,
            Dial {
                value: 52,
                zero_clicks: 1,
            }
        );

        dial.rotate(&Rotation::new(Right, 48));
        assert_eq!(
            dial,
            Dial {
                value: 0,
                zero_clicks: 2,
            }
        );

        dial.rotate(&Rotation::new(Left, 5));
        assert_eq!(
            dial,
            Dial {
                value: 95,
                zero_clicks: 2,
            }
        );

        dial.rotate(&Rotation::new(Right, 60));
        assert_eq!(
            dial,
            Dial {
                value: 55,
                zero_clicks: 3,
            }
        );

        dial.rotate(&Rotation::new(Left, 55));
        assert_eq!(
            dial,
            Dial {
                value: 0,
                zero_clicks: 4,
            }
        );

        dial.rotate(&Rotation::new(Left, 1));
        assert_eq!(
            dial,
            Dial {
                value: 99,
                zero_clicks: 4,
            }
        );

        dial.rotate(&Rotation::new(Left, 99));
        assert_eq!(
            dial,
            Dial {
                value: 0,
                zero_clicks: 5,
            }
        );

        dial.rotate(&Rotation::new(Right, 14));
        assert_eq!(
            dial,
            Dial {
                value: 14,
                zero_clicks: 5,
            }
        );

        dial.rotate(&Rotation::new(Left, 82));
        assert_eq!(
            dial,
            Dial {
                value: 32,
                zero_clicks: 6,
            }
        );
    }

    #[test]
    fn test_zero_clicks() {
        let mut dial = Dial::new(50);
        dial.rotate(&Rotation {
            direction: Direction::Right,
            distance: 1_000,
        });
        assert_eq!(dial.zero_clicks, 10);
    }
}
