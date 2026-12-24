module GameId exposing (GameId, random)

import Random


type alias GameId =
    String


{-| Three words that are easy to read out, such as "brave-otters-dance".

There are over a million of them, and the server forgets a game an hour after its
players leave. If a game with the same words is still there, the server refuses to
create another and the app tries new words.

-}
random : Random.Generator GameId
random =
    Random.map3 (\adjective animals verb -> String.join "-" [ adjective, animals, verb ])
        adjectives
        animalNames
        verbs


adjectives : Random.Generator String
adjectives =
    Random.uniform "able" <|
        String.words """
            agile amber ancient azure bold brave breezy bright bubbly busy calm careful
            cheerful chilly clever cosmic cozy crafty crimson curious daring dazzling eager
            early electric elegant epic fancy fast fearless fluffy friendly frosty funky
            fuzzy gentle giant giddy golden graceful grand great green groovy happy hasty
            honest humble jazzy jolly joyful keen kind lively loyal lucky magic mellow merry
            mighty mystic neat nimble noble orange patient peppy perky playful polite proud
            purple quick quiet rapid royal rusty sandy scarlet serene shiny silent silly
            silver sleepy smart snowy sparkly speedy spotty stellar striped sunny swift tidy
            tiny turbo velvet violet vivid wacky warm wise witty yellow zesty
        """


animalNames : Random.Generator String
animalNames =
    Random.uniform "alpacas" <|
        String.words """
            ants badgers bats bears beavers bees beetles bison bobcats buffaloes bunnies
            camels canaries cats cheetahs chickens cobras cougars cows coyotes crabs cranes
            crickets crows deer dingoes dogs dolphins donkeys doves dragons ducks eagles
            eels elephants falcons ferrets finches flamingos foxes frogs geckos geese
            gerbils giraffes goats gorillas hamsters hares hawks hedgehogs herons hippos
            horses hyenas iguanas jaguars kittens koalas ladybugs lemurs leopards lions
            lizards llamas lobsters lynxes magpies meerkats mice moles monkeys moose moths
            narwhals newts octopuses ostriches otters owls pandas panthers parrots pelicans
            penguins pigeons ponies puffins pumas puppies rabbits raccoons ravens rhinos
            robins salmon seals sharks sheep sloths snails sparrows spiders squids squirrels
            storks swans tigers toads toucans turkeys turtles unicorns walruses weasels
            whales wolves wombats yaks zebras
        """


verbs : Random.Generator String
verbs =
    Random.uniform "arrive" <|
        String.words """
            bake balance bounce bow build camp celebrate chat cheer chuckle clap climb
            compete cook count create dance dash daydream decide discover dive draw dream
            drift drum explore fish float flip fly gallop gather giggle glide glow grin hike
            hop hum hurry imagine invent jog joke juggle jump knit laugh leap learn listen
            march meditate meet mingle nap nod paddle paint parade party play plan ponder
            practice prance pretend race read relax rest roam roll run sail sing skate
            sketch ski skip sleep slide smile sneak soar spin splash sprint stretch stroll
            surf swim swing tango think travel trot twirl unite wait walk waltz wander wave
            whisper whistle win wink wonder work write yawn yodel zoom
        """
