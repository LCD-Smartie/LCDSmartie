# Network adapter and IP address mappings

The Net Stats tab uses permanent Smartie adapter numbers so commands continue targeting a specific interface when Windows changes its interface enumeration. The mapping is saved per INI.

## Network Adapter Manager

Open the adapter manager from Net Stats. The left panel shows saved Smartie assignments with their preferred IP and current status. The right panel lists interfaces detected by Windows. The Smartie number shown in each list is the number used by screen commands and actions. A dash in the detected list means no number is assigned.

1. Select the desired detected interface on the right.
2. Enter a Smartie number or choose **Next free**. Click **Assign / rebind** to associate it with the interface. Rebinding or moving an existing number prompts for confirmation because commands using that number may change target.
3. Select an assigned number on the left and click **IP addresses...** to manage its numbered addresses, or **Release number** to remove the assignment.
4. Click **Save mappings** to persist your changes to the current INI. Cancel discards pending changes.

**Connected only** hides disconnected or missing assignments. **Hide filter interfaces** hides Windows filter interfaces, and **Hardware adapters only** limits the displayed list to hardware adapters. These filters affect visibility. Hidden assignments retain their numbers. Clear the appropriate filters to see them again, and use **Refresh interfaces** to rescan Windows.

## IP Address Manager

An adapter can have several addresses. Its IP Address Manager assigns permanent address numbers independently of other adapters.

- **Fixed IP** binds a slot to the chosen address. The slot remains reserved if the address disappears.
- **Follow DHCP IPv4 / IPv6** follows the current dynamic lease of that family, including when it changes.
- **Set preferred** selects the slot used when a command omits the address number. **Use automatic** selects the currently detected default IP.

For example, `$NetIPaddress(1)` displays the preferred IP of adapter 1, while `$NetIPaddress(1,2)` displays numbered address 2 of that adapter. Existing numbered Net Stats commands remain supported. An address or adapter that is unavailable can be reported using the configured LCD exception handling.

Select a detected address and binding mode, choose the desired address number, and use **Assign / rebind**. Press OK to return to the adapter manager, then Save mappings to persist both the adapter and address assignments.
