
import sys
from math import isnan

def where_thing(thing, instructions, lvl = 0):

   instruction_matches = [ instruction.split() for instruction in instructions if instruction.split()[0] == thing]

   print("  "*lvl, "Matches for ", thing," : ", instruction_matches)

   for instruction in instruction_matches:

      print("  "*lvl, " instruction : ", instruction)

      if 'at' in instruction:

         loc_str = instruction[-1].split(',')

         return [int(loc) for loc in loc_str]

      elif 'from' in instruction:

         delta_str = instruction[-3].split(',')
         other_thing_loc = where_thing( instruction[-1], instructions, lvl = lvl+1)

         if not isnan(other_thing_loc[0]):
            return [other_thing_loc[i] + int(delta_str[i]) for i in range(2)]

      elif 'between' in instruction:

         other_thing_loc_a = where_thing(instruction[-3], instructions, lvl = lvl+1)
         other_thing_loc_b = where_thing(instruction[-1], instructions, lvl = lvl+1)

         if not ( isnan(other_thing_loc_a[0]) or isnan(other_thing_loc_b[0]) ):
            return [(other_thing_loc_a[i] + other_thing_loc_b[i])/2 for i in range(2)]

   return [float('nan')] * 2

if __name__ == '__main__':

   path = './instructions.txt'

   target_thing ="X"

   with open("instructions.txt") as file:

      instructions = [line for line in file]

   loc_target = where_thing(target_thing, instructions)

   print()
   print("Result")
   print("------")
   print(target_thing, " is at location ", loc_target)
      # instructions_ref = instructions.copy()

      # reverse_instructions =[]
      # for i, instructions_ref in enumerate(instructions):
      #    instruction = instructions_ref.split()

      #    if 'from' in instruction:

      #       target = instructions_ref[-1]
      #       source = instructions_ref[0]

      #       instruction_matches = [ line.split() for line in instructions_ref if line.split()[0] == target]

      #       if target =='MSMWW':
      #          print("check",instruction_matches)

      #       if len(instruction_matches) == 0:
      #          print()
      #          print(instructions[i])

      #          delta_str = instruction[2].split(',')

      #          instructions[i] = \
      #             target + \
      #             ' is ' + \
      #             str( -1 * int(delta_str[0])) + \
      #             ',' + \
      #             str( -1 * int(delta_str[1])) + \
      #             ' from ' + \
      #             source

               # print(instructions[i])


