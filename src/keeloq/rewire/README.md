To compile: rwc --start=RW_KeeLoqReceiver.start rewire/RW_KeeLoqReceiver.hs -o rewire/RW_KeeLoqReceiver.sv

To generate cryptol: rwc --cryptol --start=RW_KeeLoqReceiver.start rewire/RW_KeeLoqReceiver.hs -o top_level.cry
