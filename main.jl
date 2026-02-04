import HiGHS, SDDPlab

SDDPlab.main("4ree", HiGHS.Optimizer)
SDDPlab.main("4ree_min0_max0", HiGHS.Optimizer)
SDDPlab.main("4ree_cyclic", HiGHS.Optimizer)
SDDPlab.main("4ree_min0_max0_cyclic", HiGHS.Optimizer)
SDDPlab.main("4ree_cyclic_lowIter", HiGHS.Optimizer)
SDDPlab.main("4ree_min0_max0_cyclic_lowIter", HiGHS.Optimizer)